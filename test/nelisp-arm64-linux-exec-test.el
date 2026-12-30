;;; nelisp-arm64-linux-exec-test.el --- AArch64 Linux programs, linked and run  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The layers above the instruction encoder, each judged from outside:
;; relocations by GNU ld, the calling convention by code that gcc compiled,
;; system calls and program loading by running the program (qemu-aarch64 on
;; other hosts).  test/nelisp-asm-arm64-gas-test.el covers the encoder.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'nelisp-asm-arm64)
(require 'nelisp-elf-write)
(require 'nelisp-static-linker)
(require 'nelisp-aot-compiler)
(require 'nelisp-signal-compiler)
(require 'nelisp-arm64-test-support
         (expand-file-name "nelisp-arm64-test-support"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))
(require 'nelisp-standalone-build
         (expand-file-name "../scripts/nelisp-standalone-build"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))

(defmacro nelisp-arm64-exec-test--with-dir (dir &rest body)
  "Run BODY with DIR bound to a fresh directory, removed afterwards."
  (declare (indent 1))
  `(let ((,dir (make-temp-file "nelisp-arm64-exec" t)))
     (unwind-protect (progn ,@body)
       (delete-directory ,dir t))))

(defun nelisp-arm64-exec-test--tool (dir name &rest args)
  "Run the AArch64 tool NAME with ARGS in DIR; fail with its output on error."
  (let ((program (nelisp-arm64-test-need (nelisp-arm64-test-tool name)
                                         (concat "AArch64 " name)))
        (default-directory (file-name-as-directory dir)))
    (with-temp-buffer
      (unless (eql 0 (apply #'call-process program nil t nil args))
        (ert-fail (list name args (buffer-string))))
      (buffer-string))))

(defun nelisp-arm64-exec-test--bytes (file)
  "Return the contents of FILE as a unibyte string."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

;;;; Relocations against GNU ld

(defconst nelisp-arm64-exec-test--fill #x3000
  "Bytes between the referring code and its targets: several 4 KiB pages.")

(defun nelisp-arm64-exec-test--reloc-units ()
  "Return units that use every AArch64 relocation, both directions."
  (let ((a (nelisp-asm-arm64-make-buffer))
        (b (nelisp-asm-arm64-make-buffer)))
    (nelisp-asm-arm64-ret a)            ; `early', behind the references
    (dotimes (_ (/ nelisp-arm64-exec-test--fill 4))
      (nelisp-asm-arm64-nop a))
    (dolist (sym '("early" "late" "ro" "rw"))
      (dolist (addend '(0 8 4092))
        (nelisp-asm-arm64-adrp a 'x3 sym addend)
        (nelisp-asm-arm64-add-abs-lo12-nc a 'x4 'x3 sym addend)))
    (dolist (sym '("early" "late"))
      (nelisp-asm-arm64-emit-reloc a 'b26-pc sym)
      (nelisp-asm-arm64--emit-word a #x94000000))
    (dotimes (_ (/ nelisp-arm64-exec-test--fill 4))
      (nelisp-asm-arm64-nop b))
    (nelisp-asm-arm64-ret b)
    (list (nelisp-link-unit-make
           "a.o"
           (list (cons 'text (nelisp-asm-arm64-buffer-bytes a))
                 (cons 'rodata (make-string 24 ?r))
                 (cons 'data (make-string 24 0)))
           (list (nelisp-link-symbol "early" 0 :section 'text)
                 (nelisp-link-symbol "ro" 5 :section 'rodata)
                 (nelisp-link-symbol "rw" 16 :section 'data))
           (append (nelisp-asm-arm64-buffer-relocs a)
                   (list (list :type 'abs64 :symbol "late" :offset 0
                               :addend 0 :section 'data)
                         (list :type 'abs64 :symbol "ro" :offset 8
                               :addend 3 :section 'data))))
          (nelisp-link-unit-make
           "b.o"
           (list (cons 'text (nelisp-asm-arm64-buffer-bytes b)))
           (list (nelisp-link-symbol "late" nelisp-arm64-exec-test--fill
                                     :section 'text))
           nil))))

(defun nelisp-arm64-exec-test--reloc-source ()
  "Return the GNU as text of `nelisp-arm64-exec-test--reloc-units'."
  (let ((words (/ nelisp-arm64-exec-test--fill 4)))
    (concat
     ".text\n.globl early,late,ro,rw\nearly: ret\n"
     (format ".rept %d\nnop\n.endr\n" words)
     (mapconcat
      (lambda (sym)
        (mapconcat (lambda (addend)
                     (format "adrp x3, %s+%d\nadd x4, x3, :lo12:%s+%d\n"
                             sym addend sym addend))
                   '(0 8 4092) ""))
      '("early" "late" "ro" "rw") "")
     "bl early\nbl late\n"
     (format ".rept %d\nnop\n.endr\nlate: ret\n" words)
     ".section .rodata\n.ascii \"rrrrr\"\nro: .ascii \"rrrrrrrrrrrrrrrrrrr\"\n"
     ".data\n.quad late, ro+3\nrw: .quad 0\n")))

(ert-deftest nelisp-arm64-linux-relocations-match-gnu-ld ()
  "The static linker patches the same words as GNU ld at the same addresses."
  (nelisp-arm64-exec-test--with-dir dir
    (dolist (layout '(((text . #x400100) (rodata . #x40a000)
                       (data . #x41fff8) (bss . #x420100))
                      ;; Far data, and text that starts late in its page.
                      ((text . #x400ffc) (rodata . #x7000123)
                       (data . #x7ffff010) (bss . #x80000000))))
      (let* ((bytes (plist-get (nelisp-link-units-2pass
                                (nelisp-arm64-exec-test--reloc-units)
                                layout 'aarch64)
                               :bytes)))
        (with-temp-file (expand-file-name "t.s" dir)
          (insert (nelisp-arm64-exec-test--reloc-source)))
        (with-temp-file (expand-file-name "t.ld" dir)
          (insert (format "SECTIONS { .text %d : SUBALIGN(1) { *(.text) }
.rodata %d : SUBALIGN(1) { *(.rodata) } .data %d : SUBALIGN(1) { *(.data) }
/DISCARD/ : { *(.note*) } }"
                          (cdr (assq 'text layout)) (cdr (assq 'rodata layout))
                          (cdr (assq 'data layout)))))
        (nelisp-arm64-exec-test--tool dir "as" "-o" "t.o" "t.s")
        (nelisp-arm64-exec-test--tool dir "ld" "-T" "t.ld" "-e" "early"
                                      "-o" "t" "t.o")
        (dolist (section '(text rodata data))
          (nelisp-arm64-exec-test--tool
           dir "objcopy" "-O" "binary" "-j" (format ".%s" section) "t" "t.bin")
          (ert-info ((format "%s of %S" section layout))
            (should (equal (nelisp-link--bytes-or-empty bytes section)
                           (nelisp-arm64-exec-test--bytes
                            (expand-file-name "t.bin" dir))))))))))

(ert-deftest nelisp-arm64-linux-object-relocation-numbers ()
  "An ET_REL object names AArch64 relocations: GNU ld links it to the same bytes.
Before, `abs64' was written as number 1, which is x86-64's."
  (nelisp-arm64-exec-test--with-dir dir
    (let* ((unit (car (nelisp-arm64-exec-test--reloc-units)))
           (sections (plist-get unit :sections))
           (layout '((text . #x400100) (rodata . #x40a000) (data . #x41fff8)
                     (bss . #x420100)))
           (late (nth 1 (nelisp-arm64-exec-test--reloc-units))))
      (dolist (spec (list (cons "a.o" unit) (cons "b.o" late)))
        (let ((sections (plist-get (cdr spec) :sections)))
          (nelisp-elf-write-binary
           (expand-file-name (car spec) dir)
           (list :e-type 'rel :machine 'aarch64
                 :text (cdr (assq 'text sections))
                 :rodata (cdr (assq 'rodata sections))
                 :data (cdr (assq 'data sections))
                 :symbols
                 (append (plist-get (cdr spec) :symbols)
                         (and (equal (car spec) "a.o")
                              (list (list :name "late" :value 0 :size 0
                                          :section 'undef :bind 'global
                                          :type 'notype))))
                 :relocs (plist-get (cdr spec) :relocs)))))
      (ignore sections)
      (let ((text (nelisp-arm64-exec-test--tool dir "readelf" "-rW" "a.o")))
        (dolist (name '("R_AARCH64_ABS64" "R_AARCH64_ADR_PREL_PG_HI21"
                        "R_AARCH64_ADD_ABS_LO12_NC" "R_AARCH64_CALL26"))
          (should (string-match-p (concat name "\\b") text))))
      (with-temp-file (expand-file-name "t.ld" dir)
        (insert (format "SECTIONS { .text %d : SUBALIGN(1) { *(.text) }
.rodata %d : SUBALIGN(1) { *(.rodata) } .data %d : SUBALIGN(1) { *(.data) }
/DISCARD/ : { *(.note*) } }" #x400100 #x40a000 #x41fff8)))
      (nelisp-arm64-exec-test--tool dir "ld" "-T" "t.ld" "-e" "early"
                                    "-o" "t" "a.o" "b.o")
      (let ((bytes (plist-get (nelisp-link-units-2pass (list unit late)
                                                       layout 'aarch64)
                              :bytes)))
        (dolist (section '(text data))
          (nelisp-arm64-exec-test--tool
           dir "objcopy" "-O" "binary" "-j" (format ".%s" section) "t" "t.bin")
          (should (equal (nelisp-link--bytes-or-empty bytes section)
                         (nelisp-arm64-exec-test--bytes
                          (expand-file-name "t.bin" dir)))))))))

(ert-deftest nelisp-arm64-linux-x86-relocations-are-refused ()
  "An x86-64 PC-relative relocation in an AArch64 object is an error."
  (dolist (type '(pc32 plt32))
    (should-error
     (nelisp-elf-write-binary
      (make-temp-name (expand-file-name "never" temporary-file-directory))
      (list :e-type 'rel :machine 'aarch64 :text (make-string 8 0)
            :symbols (list (list :name "f" :value 0 :size 0 :section 'text
                                 :bind 'global :type 'func))
            :relocs (list (list :type type :symbol "f" :offset 0 :addend 0
                                :section 'text)))))))

;;;; Loading

(defun nelisp-arm64-exec-test--data-program (file)
  "Write to FILE a program that changes .data and then exits with its value.
Its last code byte is close before .data, so a page that holds both must stay
executable after the writable segment is mapped."
  (let ((buf (nelisp-asm-arm64-make-buffer)))
    (nelisp-asm-arm64-adrp buf 'x1 "cell")
    (nelisp-asm-arm64-add-abs-lo12-nc buf 'x1 'x1 "cell")
    (nelisp-asm-arm64-ldr-imm buf 'x0 'x1 0)
    (nelisp-asm-arm64-add-imm buf 'x0 'x0 2)
    (nelisp-asm-arm64-str-imm buf 'x0 'x1 0)
    (nelisp-asm-arm64-ldr-imm buf 'x0 'x1 0)
    (nelisp-asm-arm64-mov-imm64 buf 'x8 93)
    (nelisp-asm-arm64-svc buf 0)
    (nelisp-link-units
     file
     (list (nelisp-link-unit-make
            "p.o"
            (list (cons 'text (nelisp-asm-arm64-buffer-bytes buf))
                  (cons 'data (unibyte-string 40 0 0 0 0 0 0 0)))
            (list (nelisp-link-symbol "_start" 0 :section 'text)
                  (nelisp-link-symbol "cell" 0 :section 'data))
            (nelisp-asm-arm64-buffer-relocs buf)))
     "_start" nil 'aarch64)
    (set-file-modes file #o755)))

(ert-deftest nelisp-arm64-linux-segments-suit-every-page-size ()
  "Code and data share no 64 KiB page, the largest page of an arm64 kernel.
With 4 KiB alignment such a kernel maps the writable segment over the code.
The addresses decide this test: qemu 8.2 ran the old layout too, under each
page size below, so those runs only show that the new one loads."
  (nelisp-arm64-exec-test--with-dir dir
    (let ((file (expand-file-name "p" dir)) (loads nil))
      (nelisp-arm64-exec-test--data-program file)
      (with-temp-buffer
        (insert (nelisp-arm64-exec-test--tool dir "readelf" "-lW" "p"))
        (goto-char (point-min))
        (while (re-search-forward
                (concat "LOAD +0x\\([0-9a-f]+\\) 0x\\([0-9a-f]+\\) 0x[0-9a-f]+ "
                        "0x[0-9a-f]+ 0x\\([0-9a-f]+\\) .* 0x\\([0-9a-f]+\\)$")
                nil t)
          (push (mapcar (lambda (i) (string-to-number (match-string i) 16))
                        '(1 2 3 4))
                loads)))
      (setq loads (nreverse loads))
      (should (= (length loads) 2))
      (dolist (load loads)
        (pcase-let ((`(,offset ,address ,_size ,align) load))
          (should (= align #x10000))
          (should (= (mod offset align) (mod address align)))))
      (should (< (/ (+ (nth 1 (car loads)) (nth 2 (car loads)) -1) #x10000)
                 (/ (nth 1 (cadr loads)) #x10000)))
      (should (equal (nelisp-arm64-test-run file) '(42 . "")))
      (unless nelisp-arm64-test-host-p
        (dolist (page '("4096" "16384" "65536"))
          (ert-info ((concat "page size " page))
            (should (eql 42 (call-process nelisp-arm64-test-qemu nil nil nil
                                          "-p" page file)))))))))

;;;; Calling convention against gcc

(defun nelisp-arm64-exec-test--link-with-c (dir source c)
  "Compile SOURCE here and C with gcc, link both, and run the program."
  (nelisp-aot-compile-to-object source (expand-file-name "n.o" dir)
                                :arch 'aarch64)
  (with-temp-file (expand-file-name "c.c" dir) (insert c))
  (nelisp-arm64-exec-test--tool dir "gcc" "-O1" "-static" "-Wall" "-Werror"
                                "-o" "t" "c.c" "n.o")
  (nelisp-arm64-test-run (expand-file-name "t" dir)))

(defun nelisp-arm64-exec-test--weigh (names)
  "Return an expression that depends on every one of NAMES and its position."
  (let ((form 0) (i 0))
    (dolist (name names form)
      (setq i (1+ i) form `(+ ,form (* ,name ,(+ i (* i i))))))))

(ert-deftest nelisp-arm64-linux-called-from-c ()
  "C calls our functions with 0 to 12 integer arguments.
Arguments nine and later are on the stack."
  (nelisp-arm64-exec-test--with-dir dir
    (let ((defuns nil) (c "#include <stdio.h>\n") (body "") (expected ""))
      (dotimes (n 13)
        (let* ((params (cl-loop for i below n collect (intern (format "a%d" i))))
               (values (cl-loop for i below n
                                collect (* (if (cl-oddp i) -1 1)
                                           (+ 3 (* i 1000003))))))
          (push `(defun ,(intern (format "ours%d" n)) ,params
                   ,(nelisp-arm64-exec-test--weigh params))
                defuns)
          (setq c (concat c (format "long ours%d(%s);\n" n
                                    (if (= n 0) "void"
                                      (mapconcat (lambda (_) "long")
                                                 params ","))))
                body (concat body
                             (format "printf(\"%%ld\\n\", ours%d(%s));\n" n
                                     (mapconcat (lambda (v) (format "%dL" v))
                                                values ",")))
                expected
                (concat expected
                        (format "%d\n"
                                (cl-loop for v in values for i from 1
                                         sum (* v (+ i (* i i)))))))))
      (should (equal (nelisp-arm64-exec-test--link-with-c
                      dir `(seq ,@(nreverse defuns))
                      (concat c "int main(void){\n" body "return 0;}\n"))
                     (cons 0 expected))))))

(ert-deftest nelisp-arm64-linux-calls-c ()
  "Our code calls C functions with 0 to 12 arguments, evaluated left to right."
  (nelisp-arm64-exec-test--with-dir dir
    (let ((defuns nil) (c "#include <stdio.h>\n#include <stdint.h>\n")
          (body "") (expected ""))
      (dotimes (n 13)
        (let ((names (cl-loop for i below n collect (format "a%d" i))))
          (push `(defun ,(intern (format "to_c%d" n)) (seed)
                   (+ 1 (extern-call ,(intern (format "theirs%d" n))
                                     ,@(cl-loop for i below n
                                                collect `(+ seed ,(* i i))))))
                defuns)
          (setq c (concat
                   c
                   (format "long to_c%d(long);\n" n)
                   (format "__attribute__((noinline)) long theirs%d(%s) { if ((uintptr_t)__builtin_frame_address(0) & 15) return -1; return 0%s; }\n"
                           n (if names (mapconcat (lambda (x) (concat "long " x))
                                                  names ",")
                               "void")
                           (let ((i 0))
                             (mapconcat (lambda (x)
                                          (setq i (1+ i))
                                          (format "+%dL*%s" (* i i i) x))
                                        names "")))
                   )
                body (concat body (format "printf(\"%%ld\\n\", to_c%d(700));\n" n))
                expected
                (concat expected
                        (format "%d\n"
                                (1+ (cl-loop for i below n
                                             sum (* (expt (1+ i) 3)
                                                    (+ 700 (* i i))))))))))
      (should (equal (nelisp-arm64-exec-test--link-with-c
                      dir `(seq ,@(nreverse defuns))
                      (concat c "int main(void){\n" body "return 0;}\n"))
                     (cons 0 expected))))))

(ert-deftest nelisp-arm64-linux-calls-c-with-doubles ()
  "Our code passes doubles in d registers and integers in x registers."
  (nelisp-arm64-exec-test--with-dir dir
    (should
     (equal
      (nelisp-arm64-exec-test--link-with-c
       dir
       '(seq
         (defun ours (a b c)
           (let* ((r (f64-bits (extern-call-f64 theirs
                                                a (:f64 (bits-to-f64 b))
                                                (+ a 1) (:f64 (bits-to-f64 c))))))
             r)))
       (concat "#include <stdio.h>\n#include <string.h>\n"
               "double theirs(long i, double x, long j, double y)"
               " { return i * 1000 + j * 100 + x * 10 + y; }\n"
               "long ours(long, long, long);\n"
               "int main(void){double x = 2.5, y = 0.25, r; long b, c, o;\n"
               " memcpy(&b, &x, 8); memcpy(&c, &y, 8); o = ours(3, b, c);\n"
               " memcpy(&r, &o, 8); printf(\"%.2f\\n\", r); return 0;}\n"))
      (cons 0 "3425.25\n")))))

(ert-deftest nelisp-arm64-linux-preserves-callee-saved-registers ()
  "A call of our code keeps x19-x28, x29, sp and d8-d15, as AAPCS64 asks."
  (nelisp-arm64-exec-test--with-dir dir
    (should
     (equal
      (nelisp-arm64-exec-test--link-with-c
       dir
       '(seq (defun leafy (a b) (let* ((x (* a b)) (y (+ x a)))
                                  (while (> x 0) (setq x (- x 7)))
                                  (+ x y)))
             (defun busy (a b c)
               (let* ((p (leafy a b)) (q (leafy b c)) (r (leafy p q)))
                 (+ (* p 3) (+ q (extern-call theirs r a))))))
       (concat
        "#include <stdio.h>\n#include <string.h>\n"
        "long busy(long,long,long);\n"
        "long theirs(long a,long b){return a^b;}\n"
        ;; Fill the registers, call, and store them again.
        "__asm__(\".text\\n.globl probe\\nprobe:\\n"
        "stp x29,x30,[sp,#-16]!\\n stp x19,x20,[sp,#-16]!\\n"
        "stp x21,x22,[sp,#-16]!\\n stp x23,x24,[sp,#-16]!\\n"
        "stp x25,x26,[sp,#-16]!\\n stp x27,x28,[sp,#-16]!\\n"
        "stp d8,d9,[sp,#-16]!\\n stp d10,d11,[sp,#-16]!\\n"
        "stp d12,d13,[sp,#-16]!\\n stp d14,d15,[sp,#-16]!\\n"
        "stp x0,x1,[sp,#-16]!\\n"
        "ldp x19,x20,[x0]\\n ldp x21,x22,[x0,#16]\\n ldp x23,x24,[x0,#32]\\n"
        "ldp x25,x26,[x0,#48]\\n ldp x27,x28,[x0,#64]\\n ldr x29,[x0,#80]\\n"
        "ldp d8,d9,[x0,#88]\\n ldp d10,d11,[x0,#104]\\n"
        "ldp d12,d13,[x0,#120]\\n ldp d14,d15,[x0,#136]\\n"
        "mov x0,#5\\n mov x1,#6\\n mov x2,#7\\n bl busy\\n"
        "ldp x9,x1,[sp]\\n"
        "stp x19,x20,[x1]\\n stp x21,x22,[x1,#16]\\n stp x23,x24,[x1,#32]\\n"
        "stp x25,x26,[x1,#48]\\n stp x27,x28,[x1,#64]\\n str x29,[x1,#80]\\n"
        "stp d8,d9,[x1,#88]\\n stp d10,d11,[x1,#104]\\n"
        "stp d12,d13,[x1,#120]\\n stp d14,d15,[x1,#136]\\n"
        "add sp,sp,#16\\n"
        "ldp d14,d15,[sp],#16\\n ldp d12,d13,[sp],#16\\n"
        "ldp d10,d11,[sp],#16\\n ldp d8,d9,[sp],#16\\n"
        "ldp x27,x28,[sp],#16\\n ldp x25,x26,[sp],#16\\n"
        "ldp x23,x24,[sp],#16\\n ldp x21,x22,[sp],#16\\n"
        "ldp x19,x20,[sp],#16\\n ldp x29,x30,[sp],#16\\n ret\\n\");\n"
        "long probe(long*,long*);\n"
        "int main(void){long in[19],out[19];"
        "for(int i=0;i<19;i++){in[i]=0x1122334455660000L+i*0x101;out[i]=0;}"
        "probe(in,out);puts(memcmp(in,out,sizeof in)?\"changed\":\"kept\");"
        "return 0;}\n"))
      '(0 . "kept\n")))))

;;;; Whole programs without a linker

(ert-deftest nelisp-arm64-linux-static-programs-match-x86-64 ()
  "`nelisp-aot-compile-sexp' writes AArch64 programs that act as the x86-64 ones.
The x86-64 output is compared where it can run."
  (nelisp-arm64-exec-test--with-dir dir
    (cl-loop
     for (source . expected) in
     '(((seq (write "Hello from AArch64\n") (exit 0))
        . (0 . "Hello from AArch64\n"))
       ((seq (defun fact (n) (if (< n 2) 1 (* n (fact (- n 1)))))
             (write "a") (write "") (write "b\n") (exit (- (fact 5) 20)))
        . (100 . "ab\n"))
       ((seq (defun count (n) (let ((i 0) (s 0))
                                (seq (while (< i n)
                                       (seq (setq i (+ i 1))
                                            (setq s (+ s i))))
                                     s)))
             (exit (cond ((= (count 100) 5050) 7) (t 1))))
        . (7 . ""))
       ((seq (static-imm32-table-define "t" (5 77 9)) (write "table\n")
             (exit (static-imm32-table-lookup "t" (+ 0 1))))
        . (77 . "table\n")))
     do (dolist (arch '(aarch64 x86_64))
          (when (or (eq arch 'aarch64)
                    (and (eq system-type 'gnu/linux)
                         (string-prefix-p "x86_64" system-configuration)))
            (let ((file (expand-file-name (symbol-name arch) dir)))
              (nelisp-aot-compile-sexp source file :arch arch)
              (ert-info ((format "%s: %S" arch source))
                (should
                 (equal expected
                        (if (eq arch 'aarch64) (nelisp-arm64-test-run file)
                          (with-temp-buffer
                            (let ((status (call-process file nil t)))
                              (cons status (buffer-string))))))))))))))

;;;; Frames

(ert-deftest nelisp-arm64-linux-syscalls-match-c ()
  "`syscall-direct' passes six arguments and returns -errno, as C sees it.
The C side makes the same calls through its library, then compares."
  (nelisp-arm64-exec-test--with-dir dir
    (should
     (equal
      (nelisp-arm64-exec-test--link-with-c
       dir
       '(seq (defun raw_syscall (nr a b c d e f)
               (syscall-direct nr a b c d e f))
             (defun map_page (fd)
               (syscall-direct 222 0 65536 1 2 fd 65536)))
       (concat
        "#define _GNU_SOURCE\n#include <stdio.h>\n#include <errno.h>\n"
        "#include <string.h>\n#include <unistd.h>\n#include <sys/mman.h>\n"
        "#include <sys/syscall.h>\n"
        "long raw_syscall(long,long,long,long,long,long,long);\n"
        "long map_page(long);\n"
        "static long viac(long nr,long a,long b,long c){"
        "long r=syscall(nr,a,b,c);return r<0?-errno:r;}\n"
        "int main(void){"
        ;; A mapping needs all six arguments, the file offset last.
        "int fd=memfd_create(\"x\",0);char block[65536];"
        "for(int i=0;i<2;i++){memset(block,'a'+i,sizeof block);"
        "if(write(fd,block,sizeof block)!=sizeof block)return 2;}"
        "char*p=(char*)map_page(fd);if((long)p<0)return 3;"
        "char want[65536];if(pread(fd,want,65536,65536)!=65536)return 4;"
        "printf(\"%d\\n\",memcmp(p,want,65536));"
        "printf(\"%d\\n\",raw_syscall(SYS_close,-1,0,0,0,0,0)"
        "==viac(SYS_close,-1,0,0));"
        "printf(\"%d\\n\",raw_syscall(SYS_getpid,0,0,0,0,0,0)==getpid());"
        "printf(\"%d\\n\",raw_syscall(SYS_lseek,fd,-1,0,0,0,0)"
        "==viac(SYS_lseek,fd,-1,0));"
        "return 0;}\n"))
      '(0 . "0\n1\n1\n1\n")))))

(ert-deftest nelisp-arm64-linux-clocks-match-c ()
  "The reader's hand-written and compiled clocks give the time C sees.
`nl_os_float_time' passed its system call number in the register that
Darwin uses, so the kernel ran whichever call came before."
  (nelisp-arm64-exec-test--with-dir dir
    (cl-letf (((symbol-function 'nelisp-standalone-arena-rewrite-target)
               (lambda (&rest _) 'linux-aarch64)))
      (let* ((unit (nelisp-standalone--float-time-unit))
             (text (cdr (assq 'text (plist-get unit :sections))))
             (monotonic (plist-get
                         (cl-find "nl_os_monotonic_ns" (plist-get unit :symbols)
                                  :key (lambda (s) (plist-get s :name))
                                  :test #'equal)
                         :value)))
        (should
         (equal
          (nelisp-arm64-exec-test--link-with-c
           dir (cons 'seq (nelisp-standalone--os-time-forms))
           (concat
            "#include <stdio.h>\n#include <stdlib.h>\n#include <string.h>\n"
            "#include <time.h>\n#include <sys/time.h>\n#include <unistd.h>\n"
            "asm(\".text\\n.balign 16\\nclocks:\\n.byte "
            (mapconcat #'number-to-string text ",")
            (format (concat "\\n.global nl_os_float_time\\n"
                            "nl_os_float_time=clocks\\n"
                            ".global nl_os_monotonic_ns\\n"
                            "nl_os_monotonic_ns=clocks+%d\\n.balign 4\");\n")
                    monotonic)
            "void*nl_alloc_bytes(long n,long a){return calloc(1,n);}\n"
            "void*nl_os_float_time(void*);long nl_os_monotonic_ns(void);\n"
            "long nl_os_unix_usec(void);long nl_os_unix_time(void);\n"
            "static double now(void){struct timeval t;gettimeofday(&t,0);"
            "return t.tv_sec+t.tv_usec/1e6;}\n"
            "int main(void){long slot[4]={9,9,9,9};double a,f,b;"
            "struct timespec m,n;getppid();"
            "a=now();void*r=nl_os_float_time(slot);b=now();"
            "memcpy(&f,slot+1,8);"
            "printf(\"%d\\n\",r==slot&&slot[0]==3&&a<=f&&f<=b);"
            "a=now();f=nl_os_unix_usec()/1e6;b=now();"
            "printf(\"%d\\n\",a<=f&&f<=b);"
            "long s=time(0),t=nl_os_unix_time(),u=time(0);"
            "printf(\"%d\\n\",s-1<=t&&t<=u+1);"
            "clock_gettime(CLOCK_MONOTONIC,&m);t=nl_os_monotonic_ns();"
            "clock_gettime(CLOCK_MONOTONIC,&n);"
            "printf(\"%d\\n\",m.tv_sec*1000000000L+m.tv_nsec<=t"
            "&&t<=n.tv_sec*1000000000L+n.tv_nsec);return 0;}\n"))
          '(0 . "1\n1\n1\n1\n")))))))

(ert-deftest nelisp-arm64-linux-frame-alloc ()
  "`frame-alloc' blocks are aligned, disjoint and survive calls.
Sizes round up to whole slots, and one frame is larger than an immediate."
  (nelisp-arm64-exec-test--with-dir dir
    (should
     (equal
      (nelisp-arm64-exec-test--link-with-c
       dir
       '(seq (defun fill (p n v)
               (let* ((i 0))
                 (seq (while (< i n)
                        (seq (ptr-write-u8 p i v) (setq i (+ i 1))))
                      p)))
             (defun total (p n)
               (let* ((i 0) (s 0))
                 (seq (while (< i n)
                        (seq (setq s (+ s (ptr-read-u8 p i)))
                             (setq i (+ i 1))))
                      s)))
             (defun blocks (seed)
               (let* ((a (fill (frame-alloc 1) 1 seed))
                      (b (fill (frame-alloc 24) 24 2))
                      (c (fill (frame-alloc 6000) 6000 3))
                      (d (fill (frame-alloc-or-heap 32) 32 5))
                      (e (fill (frame-alloc-or-heap 8 :word) 8 7)))
                 (if (= (logand (logior a (logior b (logior c (logior d e))))
                                7)
                        0)
                     (+ (* 1000000 (total a 1)) (+ (* 100000 seed)
                        (+ (total b 24) (+ (total c 6000)
                           (+ (total d 32) (total e 8))))))
                   0))))
       (concat "#include <stdio.h>\nlong blocks(long);\n"
               "int main(void){printf(\"%ld\\n\", blocks(9));return 0;}\n"))
      (cons 0 (format "%d\n" (+ 9000000 900000 48 18000 160 56)))))))

(ert-deftest nelisp-arm64-linux-f64-defun-keeps-its-locals ()
  "Locals of a defun with f64 parameters lie inside its frame.
They were below the stack pointer, where the next call overwrote them."
  (nelisp-arm64-exec-test--with-dir dir
    (should
     (equal
      (nelisp-arm64-exec-test--link-with-c
       dir
       '(seq (defun halves ((a :type f64) (b :type f64))
               (let* ((x (extern-call one)) (y (+ x x)) (z (+ x y)))
                 (+ (extern-call twist x y z)
                    (+ (* 1000 (extern-call twist z y x)) (+ x (+ y z)))))))
       (concat "#include <stdio.h>\nlong halves(double,double);\n"
               "long one(void){return 1;}\n"
               "long twist(long a,long b,long c){volatile signed char big[2048];"
               "for(int i=0;i<2048;i++)big[i]=-1;return a*100+b*10+c+big[a]+1;}\n"
               "int main(void){printf(\"%ld\\n\", halves(1.5,2.5));"
               "return 0;}\n"))
      (cons 0 (format "%d\n" (+ 123 321000 6)))))))

(defun nelisp-arm64-exec-test--run-on (cpu file)
  "Run FILE as `nelisp-arm64-test-run', emulated machines being a CPU."
  (let ((process-environment (cons (concat "QEMU_CPU=" cpu)
                                   process-environment)))
    (nelisp-arm64-test-run file)))

(ert-deftest nelisp-arm64-linux-atomics-between-threads ()
  "Four threads add to one counter and take turns under a lock.
The Cortex-A72 has no LSE instructions, so it also shows that the program
needs none.  The lock guards a plain counter and an owner word: a second
owner inside it, or a lost update, changes the output."
  (nelisp-arm64-exec-test--with-dir dir
    (nelisp-aot-compile-to-object
     '(seq (defun add_many (p n)
             (let* ((i 0))
               (seq (while (< i n)
                      (seq (atomic-fetch-add p 3) (setq i (+ i 1)))) 0)))
           (defun lock_many (lock n me)
             (let* ((i 0) (bad 0))
               (seq (while (< i n)
                      (seq
                       (while (= (atomic-compare-exchange lock 0 1) 0) 0)
                       (if (= (ptr-read-u64 lock 16) 0) 0 (setq bad (+ bad 1)))
                       (ptr-write-u64 lock 16 me)
                       (ptr-write-u64 lock 8 (+ (ptr-read-u64 lock 8) 1))
                       (if (= (ptr-read-u64 lock 16) me) 0 (setq bad (+ bad 1)))
                       (ptr-write-u64 lock 16 0)
                       (if (= (atomic-compare-exchange lock 1 0) 1) 0
                         (setq bad (+ bad 1)))
                       (setq i (+ i 1))))
                    bad)))
           (defun one_add (p d) (atomic-fetch-add p d))
           (defun one_cas (p e v) (atomic-compare-exchange p e v)))
     (expand-file-name "n.o" dir) :arch 'aarch64)
    (with-temp-file (expand-file-name "c.c" dir)
      (insert "#include <stdio.h>\n#include <pthread.h>\n"
              "long add_many(long*,long);long lock_many(long*,long,long);\n"
              "long one_add(long*,long);long one_cas(long*,long,long);\n"
              "static long sum, box[3], bad[4];\n"
              "static void *work(void *a){long me=(long)a;add_many(&sum,20000);"
              "bad[me]=lock_many(box,5000,me+1);return 0;}\n"
              "int main(void){pthread_t t[4];\n"
              "for(long i=0;i<4;i++)pthread_create(t+i,0,work,(void*)i);\n"
              "for(int i=0;i<4;i++)pthread_join(t[i],0);\n"
              "printf(\"%ld %ld %ld %ld\\n\",sum,box[0],box[1],"
              "bad[0]+bad[1]+bad[2]+bad[3]);\n"
              "long v=-7,r=one_add(&v,-5);printf(\"%ld %ld\\n\",r,v);\n"
              "r=one_cas(&v,-12,1L<<62);printf(\"%ld %ld\\n\",r,v);\n"
              "r=one_cas(&v,5,6);printf(\"%ld %ld\\n\",r,v);return 0;}\n"))
    (nelisp-arm64-exec-test--tool dir "gcc" "-O1" "-static" "-Wall" "-Werror"
                                  "-pthread" "-o" "t" "c.c" "n.o")
    (dolist (cpu '("cortex-a72" "max"))
      (ert-info (cpu)
        (should (equal (nelisp-arm64-exec-test--run-on
                        cpu (expand-file-name "t" dir))
                       (cons 0 (format "%d 0 %d 0\n-7 -12\n1 %d\n0 %d\n"
                                       (* 4 3 20000) (* 4 5000)
                                       (ash 1 62) (ash 1 62)))))))))

(ert-deftest nelisp-arm64-linux-code-sync ()
  "Code rewritten in place runs in its new form after `code-sync'.
The emulator keeps its caches coherent, so this shows that the loop covers
the bytes and nothing else is touched, not that a processor would miss it;
the instructions themselves are compared with GNU as."
  (nelisp-arm64-exec-test--with-dir dir
    (should
     (equal
      (nelisp-arm64-exec-test--link-with-c
       dir
       ;; MOVZ X0, #N; RET at an address that is not line aligned.
       '(seq (defun rewrite (page n)
               (let* ((i 0) (sum 0) (at (+ page 60)))
                 (seq (while (< i n)
                        (seq (ptr-write-u32 at 0 (+ 3531603968 (* i 32)))
                             (ptr-write-u32 at 4 3596551104)
                             (setq sum (+ sum (code-sync at 8)))
                             (setq sum (+ sum (call-ptr at 0)))
                             (setq i (+ i 1))))
                      (code-sync 8 0)
                      sum))))
       (concat "#include <stdio.h>\n#include <sys/mman.h>\n"
               "long rewrite(char*,long);\nint main(void){"
               "char *p=mmap(0,65536,7,MAP_PRIVATE|MAP_ANONYMOUS,-1,0);"
               "printf(\"%ld\\n\", rewrite(p,1000));return 0;}\n"))
      (cons 0 (format "%d\n" (/ (* 999 1000) 2)))))))

(ert-deftest nelisp-arm64-linux-signal-handler-and-restorer ()
  "A handler and a restorer made here take signals and return from them.
The action is installed with the raw system call, so neither the C library's
handler wrapper nor its restorer takes part.  The program checks that the
registers and the signal mask of the interrupted code come back."
  (nelisp-arm64-exec-test--with-dir dir
    (let ((handler (nelisp-signal-compile
                    '(signo info context)
                    ;; siginfo's sival_ptr names the state.
                    '(let* ((state (ptr-read-u64 info 24)))
                       (seq (atomic-fetch-add state signo)
                            (atomic-or-u64 (+ state 8) (shl 1 (ptr-read-u64 state 24)))
                            (ptr-write-u64 state 16 (syscall-direct 39 0 0 0 0 0 0))
                            (if (= (ptr-read-u64 context 0) 0) 0
                              (syscall-direct 231 9 0 0 0 0 0))))
                    'aarch64))
          (restorer (nelisp-signal-restorer-bytes 'aarch64))
          (bytes (lambda (s) (mapconcat #'number-to-string (append s nil) ","))))
      (with-temp-file (expand-file-name "c.c" dir)
        (insert "#define _GNU_SOURCE\n#include <stdio.h>\n#include <string.h>\n"
                "#include <signal.h>\n#include <unistd.h>\n"
                "#include <sys/mman.h>\n#include <sys/syscall.h>\n"
                "static const unsigned char h[]={" (funcall bytes handler) "};\n"
                "static const unsigned char r[]={" (funcall bytes restorer) "};\n"
                "int main(void){char *p=mmap(0,65536,3,MAP_PRIVATE|MAP_ANONYMOUS,-1,0);"
                "memcpy(p,h,sizeof h);memcpy(p+8192,r,sizeof r);"
                "mprotect(p,65536,5);__builtin___clear_cache(p,p+65536);\n"
                ;; SA_SIGINFO | SA_RESTORER; every signal is masked meanwhile.
                "unsigned long a[4]={(unsigned long)p,0x04000004,"
                "(unsigned long)p+8192,-1};long s[4]={0};\n"
                "if(syscall(SYS_rt_sigaction,SIGUSR1,a,0,8))return 2;\n"
                "register long keep asm(\"x21\")=0x1234567;\n"
                "for(int i=0;i<50;i++){s[3]=i;union sigval v;v.sival_ptr=s;"
                "if(sigqueue(getpid(),SIGUSR1,v))return 3;"
                "asm volatile(\"\":\"+r\"(keep));}\n"
                "sigset_t m;sigprocmask(0,0,&m);\n"
                "printf(\"%ld %lx %d %lx %d\\n\",s[0],s[1],s[2]==getpid(),keep,"
                "sigismember(&m,SIGUSR1)+sigismember(&m,SIGINT));return 0;}\n"))
      (nelisp-arm64-exec-test--tool dir "gcc" "-O1" "-static" "-Wall" "-Werror"
                                    "-o" "t" "c.c")
      (should (equal (nelisp-arm64-test-run (expand-file-name "t" dir))
                     (cons 0 (format "%d %x 1 1234567 0\n"
                                     (* 50 10) (1- (ash 1 50)))))))))

(ert-deftest nelisp-arm64-signal-scan-rejects-forbidden-code ()
  "Calls, register branches, PC-relative data and escaping branches fail."
  (cl-flet ((word (w) (unibyte-string (logand w 255) (logand (ash w -8) 255)
                                      (logand (ash w -16) 255) (ash w -24))))
    (let ((ret (word #xd65f03c0)))
      (should (= (nelisp-signal-scan-bytes-arm64 ret) 1))
      (should (= (nelisp-signal-scan-bytes-arm64 (concat (word #x54000020) ret)) 2))
      (dolist (bad (list #x94000001 #xd63f0120 #xd61f0120 #xd65f03c0 #x10000000
                         #x90000000 #x58000000 #x14000002 #x17ffffff #x54000040
                         #xb5ffffe0 #x37ffffe0))
        (ert-info ((format "%x" bad))
          (should-error (nelisp-signal-scan-bytes-arm64 (concat (word bad) ret)))))
      (should-error (nelisp-signal-scan-bytes-arm64 ""))
      (should-error (nelisp-signal-scan-bytes-arm64 (substring ret 1))))))

;;;; Machine code of the build driver

(defconst nelisp-arm64-exec-test--scan-driver "
#include <stdio.h>
#include <sys/mman.h>
const unsigned char *scan(const unsigned char *cursor, const unsigned char *end);
int main(void)
{
  static const char set[] = \"((((\\\"\\\"ab )\";
  /* The text ends at an unmapped page: reading past END is a fault. */
  unsigned char *m = mmap(0, 131072, 3, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0), *end = m + 65536;
  unsigned long long s = 88172645463325252ULL, h = 1469598103934665603ULL;
  long calls = 0;
  munmap(end, 65536);
  for (int len = 0; len < 90; len++)
    for (int sparse = 0; sparse < 12; sparse++) {
      unsigned char *p = end - len;
      for (int k = 0; k < len; k++) {
        s ^= s << 13; s ^= s >> 7; s ^= s << 17;
        p[k] = (s >> 40) % (1 + 4 * sparse) ? 'x' + (s >> 20) % 3 : set[(s >> 30) % 11];
      }
      while (p < end) {
        const unsigned char *q = scan(p, end);
        if (q < p || q > end || (q < end && *q != '(')) return 1;
        for (const unsigned char *r = p; r < q; r++) if (*r == '(' && r[1] != '\"') return 2;
        h = (h ^ (end - q)) * 1099511628211ULL; calls++;
        p = (unsigned char *) q + 1;
      }
    }
  printf(\"%ld %llx\\n\", calls, h);
  return 0;
}
" "Walks random texts with SCAN, checks each answer and prints a hash of all.")

(ert-deftest nelisp-arm64-linux-source-scan-matches-x86-64 ()
  "The load prefilter of arm64 stops where the one of x86-64 does."
  (skip-unless (string-match-p "\\`x86_64" system-configuration))
  (let ((host (nelisp-arm64-test-need (executable-find "gcc") "gcc for the host"))
        (cross (nelisp-arm64-test-need (nelisp-arm64-test-tool "gcc") "AArch64 gcc")))
    (nelisp-arm64-exec-test--with-dir dir
      (write-region nelisp-arm64-exec-test--scan-driver nil (expand-file-name "t.c" dir) nil 'silent)
      (let ((outputs
             (cl-loop
              for (target . gcc) in `((linux-x86_64 . ,host) (linux-aarch64 . ,cross))
              for unit = (let ((nelisp-standalone--target target)) (nelisp-standalone--source-loop-scan-unit))
              for text = (cdr (assq 'text (plist-get unit :sections)))
              for file = (expand-file-name (symbol-name target) dir)
              do (write-region (concat ".text\n.balign 16\n.globl scan\nscan:\n.byte " (mapconcat #'number-to-string text ",")
                                       "\n.section .note.GNU-stack,\"\",%progbits\n")
                               nil (concat file ".s") nil 'silent)
              do (with-temp-buffer
                   (unless (eql 0 (call-process gcc nil t nil "-O1" "-static" "-o" file
                                                (expand-file-name "t.c" dir) (concat file ".s")))
                     (ert-fail (buffer-string))))
              collect (if (eq target 'linux-aarch64) (nelisp-arm64-test-run file)
                        (with-temp-buffer (cons (call-process file nil t) (buffer-string)))))))
        (should (equal 0 (car (car outputs))))
        (should (> (string-to-number (cdr (car outputs))) 1000))
        (should (equal (car outputs) (cadr outputs)))))))

(provide 'nelisp-arm64-linux-exec-test)

;;; nelisp-arm64-linux-exec-test.el ends here
