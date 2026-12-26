;;; nelisp-arm64-kernels-test.el --- The compiler's kernels on AArch64 and x86-64  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Compile every entry of `compile-elisp-objects-manifest' for both machines
;; and run each defun on the same pseudo-random arguments and memory.  The
;; x86-64 answer is the expected one.  Functions a kernel calls outside its
;; object are stubs that record their arguments and return pseudo-random words,
;; so the order and the arguments of calls are compared as well.
;;
;; Objects that make system calls are left out: random arguments would reach
;; the real kernel.  An answer is not compared when one machine refuses what
;; the other defines: division by zero traps on x86-64 only, and a misaligned
;; atomic access on AArch64 only.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'nelisp-aot-compiler)
(eval-and-compile
  (let ((here (file-name-directory (or load-file-name buffer-file-name
                                       byte-compile-current-file))))
    (add-to-list 'load-path (expand-file-name "../scripts" here))
    (add-to-list 'load-path here)))
(require 'nelisp-arm64-test-support)
(load "compile-elisp-objects" nil t)

(defvar compile-elisp-objects-manifest)

(defconst nelisp-arm64-kernels-test--driver
  (expand-file-name "fixtures/arm64-kernels-driver.c"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defconst nelisp-arm64-kernels-test--rounds 24
  "Argument sets for each defun.")

(defun nelisp-arm64-kernels-test--result-class (node)
  "Return `f64' when NODE leaves its value in the first f64 register."
  (if (or (memq (nelisp-aot-compiler--ir-kind node)
                '(f64-binop f64-call i64-to-f64 bits-to-f64))
          (eq (nelisp-aot-compiler--ir-get node :class) 'f64))
      'f64
    'gp))

(defun nelisp-arm64-kernels-test--data-references (readelf file)
  "Return the symbols whose address FILE takes, as the program READELF lists."
  (let ((out nil))
    (with-temp-buffer
      (insert (nelisp-arm64-kernels-test--run readelf "-rW" file))
      (goto-char (point-min))
      (while (re-search-forward
              "R_AARCH64_\\(?:ADR\\|ABS\\)[^ ]* +[0-9a-f]+ \\([^ \n]+\\)" nil t)
        (cl-pushnew (match-string 1) out :test #'equal)))
    out))

(defun nelisp-arm64-kernels-test--stateful-p (nm file)
  "Non-nil when the program NM lists writable data in FILE."
  (let ((case-fold-search t))
    (string-match-p " [bdc] " (nelisp-arm64-kernels-test--run nm file))))

(defun nelisp-arm64-kernels-test--compile (source file arch)
  "Compile SOURCE for ARCH to FILE; return its signatures and callees.
The value is (DEFUNS CALLEES SYSCALLS): DEFUNS holds (NAME CLASS RESULT-CLASS)
with the parameter classes, CALLEES holds (NAME . ARITY)."
  (let ((defuns nil) (callees nil) (syscalls nil) (max-lisp-eval-depth 10000))
    (cl-flet ((get (node key) (nelisp-aot-compiler--ir-get node key)))
	     (let ((on-defuns
		    (lambda (found)
		      (dolist (d found)
			(cl-pushnew
			 (list (get d :name)
                               (mapcar (lambda (c) (or c 'gp)) (get d :param-classes))
                               (nelisp-arm64-kernels-test--result-class
				(get d :body)))
			 defuns :test #'equal))
		      found))
		   (on-call
		    (lambda (node &rest _)
		      (when-let* ((name (get node :name)))
			(let ((cell (assq name callees)) (n (length (get node :args))))
			  (if cell (setcdr cell (min (cdr cell) n))
			    (push (cons name n) callees))))))
		   (on-syscall (lambda (&rest _) (setq syscalls t))))
               (unwind-protect
		   (progn
		     (advice-add 'nelisp-aot-compiler--collect-defuns
				 :filter-return on-defuns)
		     (advice-add 'nelisp-aot-compiler--emit-call-arm64
				 :before on-call)
		     (advice-add 'nelisp-aot-compiler--emit-extern-call-arm64
				 :before on-call)
		     (advice-add 'nelisp-aot-compiler--emit-syscall-direct-arm64
				 :before on-syscall)
		     (nelisp-aot-compile-to-object source file :arch arch))
		 (advice-remove 'nelisp-aot-compiler--collect-defuns on-defuns)
		 (advice-remove 'nelisp-aot-compiler--emit-call-arm64 on-call)
		 (advice-remove 'nelisp-aot-compiler--emit-extern-call-arm64 on-call)
		 (advice-remove 'nelisp-aot-compiler--emit-syscall-direct-arm64
				on-syscall))))
    (list defuns callees syscalls)))

(defun nelisp-arm64-kernels-test--run (program &rest args)
  "Run PROGRAM with ARGS and return its output, or fail."
  (with-temp-buffer
    (let ((status (apply #'call-process program nil '(t nil) nil args)))
      (unless (eql status 0)
        (ert-fail (list program args status
                        (buffer-substring (max (point-min) (- (point-max) 300))
                                          (point-max))))))
    (buffer-string)))

(defun nelisp-arm64-kernels-test--undefined (nm file)
  "Return the undefined symbols that the program NM lists for FILE."
  (split-string (nelisp-arm64-kernels-test--run
                 nm "-u" "--format=just-symbols" file)))

(defun nelisp-arm64-kernels-test--glue (kernels stubs)
  "Return the C text that runs KERNELS, with STUBS.
Each stub is (SYMBOL . ARITY), or (SYMBOL . data) for zeroed memory.  Each
kernel is (SYMBOL CLASSES RESULT STATEFUL)."
  (with-temp-buffer
    (let ((id 0))
      (dolist (s stubs)
        (setq id (1+ id))
        (let ((params (and (integerp (cdr s))
                           (cl-loop for i below (cdr s)
                                    collect (format "a%d" i)))))
          (if (eq (cdr s) 'data) (insert (format "long %s[512];\n" (car s)))
            (insert (format "long %s(%s) { long a[] = {%s}; return stub(%d, %d, a); }\n"
                            (car s)
                            (if params
				(mapconcat (lambda (p) (concat "long " p))
                                           params ", ")
                              "void")
                            (if params (string-join params ", ") "0")
                            id (cdr s))))))
      (dolist (k kernels)
        (pcase-let ((`(,name ,classes ,result ,_) k))
          (insert (format "%s %s(%s);\nstatic void run_%s(uint64_t *r) {\n"
                          (if (eq result 'f64) "double" "long") name
                          (if classes
                              (mapconcat (lambda (c)
                                           (if (eq c 'f64) "double" "long"))
                                         classes ", ")
                            "void")
                          name))
          ;; C leaves the order of arguments open, so name them first.
          (cl-loop for c in classes for i from 0
                   do (insert (if (eq c 'f64)
                                  (format "double a%d = number();" i)
                                (format "long a%d = value();" i))))
          (insert (format "*r = %s(%s(%s)); }\n"
                          (if (eq result 'f64) "bits" "") name
                          (mapconcat (lambda (i) (format "a%d" i))
                                     (number-sequence 0 (1- (length classes)))
                                     ", ")))))
      (insert "static const struct kernel kernels[] = {\n")
      (dolist (k kernels)
        (insert (format "{\"%s\", run_%s, %d},\n" (car k) (car k)
                        (if (nth 3 k) 1 0))))
      (insert (format "};\nstatic const int kernel_count = %d;\n"
                      (length kernels))))
    (buffer-string)))

(ert-deftest nelisp-arm64-kernels-agree-with-x86-64 ()
  "Every kernel answers, writes and calls the same on both machines."
  (skip-unless (and (eq system-type 'gnu/linux)
                    (string-prefix-p "x86_64" system-configuration)
                    (executable-find "gcc") (executable-find "objcopy")))
  (let* ((gcc (nelisp-arm64-test-need (nelisp-arm64-test-tool "gcc")
                                      "AArch64 gcc"))
         (qemu (nelisp-arm64-test-need nelisp-arm64-test-qemu "qemu-aarch64"))
         (tools `((x86_64 "gcc" "objcopy" "nm")
                  (aarch64 ,gcc ,(nelisp-arm64-test-tool "objcopy")
                           ,(nelisp-arm64-test-tool "nm"))))
         (dir (file-name-as-directory (make-temp-file "nelisp-arm64-kernels" t)))
         (default-directory dir)
         (number 0) (left-out 0) (defun-count 0) (kernels nil) (stubs nil) (objects nil))
    (unwind-protect
        (progn
          (dolist (entry compile-elisp-objects-manifest)
            (require (car entry))
            (let* ((source (symbol-value (plist-get (cdr entry) :source-var)))
                   (prefix (format "k%d_" (setq number (1+ number))))
                   (file (concat prefix "aarch64.o"))
                   (info (nelisp-arm64-kernels-test--compile
                          source file 'aarch64)))
              (if (nth 2 info)
                  (setq left-out (1+ left-out))
                (nelisp-arm64-kernels-test--compile
                 source (concat prefix "x86_64.o") 'x86_64)
                (dolist (tool tools)
                  (nelisp-arm64-kernels-test--run
                   (nth 2 tool) (concat "--prefix-symbols=" prefix)
                   (format "%s%s.o" prefix (car tool))))
                (push prefix objects)
                (let* ((nm (nth 3 (assq 'aarch64 tools)))
                       (undefined (nelisp-arm64-kernels-test--undefined
                                   nm file))
                       (data (cl-intersection
                              (nelisp-arm64-kernels-test--data-references
                               (nelisp-arm64-test-tool "readelf") file)
                              undefined :test #'equal))
                       (stateful (or data (nelisp-arm64-kernels-test--stateful-p
                                           nm file))))
                  (dolist (d (reverse (car info)))
                    (push (list (format "%s%s" prefix (nth 0 d)) (nth 1 d)
                                (nth 2 d) stateful)
                          kernels))
                  (dolist (name undefined)
                    (push (cons name
                                (if (member name data) 'data
                                  (or (cdr (assq (intern (substring
                                                          name (length prefix)))
                                                 (nth 1 info)))
                                      0)))
                          stubs))))))
          (setq defun-count (length kernels))
          (with-temp-file "all.c"
            (insert-file-contents nelisp-arm64-kernels-test--driver)
            (goto-char (point-max))
            (insert (nelisp-arm64-kernels-test--glue
                     (nreverse kernels) (nreverse stubs))))
          (dolist (tool tools)
            (apply #'nelisp-arm64-kernels-test--run (nth 1 tool)
                   "-O1" "-w" "-static"
                   "-Wl,-Ttext-segment=0x40000000" "-o" (symbol-name (car tool)) "all.c"
                   (mapcar (lambda (p) (format "%s%s.o" p (car tool)))
                           objects)))
          (let* ((rounds (number-to-string nelisp-arm64-kernels-test--rounds))
                 (want (split-string (nelisp-arm64-kernels-test--run
                                      (expand-file-name "x86_64") rounds "100")
                                     "\n" t))
                 (got (split-string (nelisp-arm64-kernels-test--run
                                     qemu "aarch64" rounds "400")
                                    "\n" t))
                 (outcomes nil) (bad nil))
            (when-let* ((keep (getenv "NELISP_ARM64_KERNELS_KEEP")))
              (copy-directory dir keep nil t t)
              (cl-loop for (name . lines) in `(("x.txt" . ,want) ("a.txt" . ,got))
                       do (with-temp-file (expand-file-name name keep)
                            (dolist (line lines) (insert line "\n")))))
            (should (= (length want) (length got)))
            (cl-loop for x in want for a in got
                     for fx = (nth 2 (split-string x))
                     for fa = (nth 2 (split-string a))
                     do (cl-incf (alist-get (concat fx fa) outcomes 0
                                            nil #'equal))
                     unless (or (equal x a) (equal fx "D")
                                (equal fa "B") (equal fx "T") (equal fa "T"))
                     do (push (list x a) bad))
            (message "nelisp-arm64-kernels: %d objects (%d with system calls left out), %d defuns, %d runs, x86-64/AArch64 outcomes %S, %d differ"
                     (length objects) left-out defun-count (length want)
                     outcomes (length bad))
            ;; Most runs must end in an answer, or this compares nothing.
            (should (> (alist-get "RR" outcomes 0 nil #'equal)
                       (/ (length want) 3)))
            (should-not (last bad 10))))
      (delete-directory dir t))))

(provide 'nelisp-arm64-kernels-test)

;;; nelisp-arm64-kernels-test.el ends here
