;;; nelisp-aot-vmreg-frame-test.el --- Disjoint private scratch -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(load "nelisp-aot-vmreg-test" nil t)

(defconst vmreg-frame-test--source
  '(seq (defun vfp_inc (x) (+ x 1))
        (defun vfp_run (pc sp n)
          (let* ((cell (frame-alloc-or-heap 8)) (second (frame-alloc-or-heap 64)) (i 0))
            (seq (ptr-write-u64 second 56 77)
                 (while (< i n)
                   (seq (ptr-write-u64 cell 0 (+ pc sp))
                        (setq pc (vfp_inc pc)) (setq sp (+ sp 2)) (setq i (+ i 1))))
                 (+ pc sp (ptr-read-u64 cell 0) (ptr-read-u64 second 56)))))))
(defconst vmreg-frame-test--optin '((vfp_run pc sp n i)))

(ert-deftest vmreg-frame/private-blocks-keep-register-plan ()
  (let ((nelisp-aot-compiler-vm-register-functions vmreg-frame-test--optin)
        (nelisp-aot-compiler--vm-reg-decisions nil))
    (vmreg-test--emit vmreg-frame-test--source)
    (should (eq (car (cdr (assq 'vfp_run nelisp-aot-compiler--vm-reg-decisions))) :admit))))

(ert-deftest vmreg-frame/disjointness-and-marker-controls ()
  (let* ((ir (nelisp-aot-compiler--parse vmreg-frame-test--source nil))
         (owner (cl-find 'vfp_run (nelisp-aot-compiler--collect-defuns ir)
                         :key (lambda (n) (nelisp-aot-compiler--ir-get n :name))))
         blocks)
    (nelisp-aot-compiler--walk-ir (nelisp-aot-compiler--ir-get owner :body)
      (lambda (n) (when (eq (nelisp-aot-compiler--ir-kind n) 'frame-alloc) (push n blocks))))
    (should (= (length blocks) 2))
    (should (nelisp-aot-compiler--vm-reg-private-blocks-p owner))
    (should-not (nelisp-aot-compiler--stackmap-full-reason
                 owner (nelisp-aot-compiler--ir-get owner :body) 'gp nil))
    (dolist (change '((:private-scratch nil) (:base 0) (:base -1) (:base 100000)
                      (:nslots 0) (:nslots 9) (:nslots 1.5)))
      (let* ((node (car blocks))
             (index (cl-position (car change) node)) (old (aref node (1+ index))))
        (unwind-protect
            (progn (aset node (1+ index) (cadr change))
                   (should-not (nelisp-aot-compiler--vm-reg-private-blocks-p owner)))
          (aset node (1+ index) old))))
    (let* ((node (car blocks)) (index (cl-position :base node)) (old (aref node (1+ index))))
      (unwind-protect
          (progn (aset node (1+ index) (nelisp-aot-compiler--ir-get (cadr blocks) :base))
                 (should-not (nelisp-aot-compiler--vm-reg-private-blocks-p owner)))
        (aset node (1+ index) old)))))

(ert-deftest vmreg-frame/native-calls-and-scratch-preserve-state ()
  (skip-unless (and (eq system-type 'gnu/linux) (string-match-p "x86_64" system-configuration)))
  (dolist (optin (list nil vmreg-frame-test--optin))
    (let ((path (make-temp-file "vmreg-private-frame-"))
          (nelisp-aot-compiler-vm-register-functions optin))
      (unwind-protect
          (progn
            (nelisp-aot-compile-sexp
             `(seq ,@(cdr vmreg-frame-test--source) (exit (vfp_run 1 2 5))) path)
            (should (= (call-process path nil nil nil) 110)))
        (delete-file path)))))

(ert-deftest vmreg-frame/plain-large-and-real-observers-stay-opaque ()
  (dolist (body '((frame-alloc 8) (frame-alloc-or-heap 65)
                  (seq (frame-alloc-or-heap 8) (aot-current-sp))
                  (seq (frame-alloc-or-heap 8) (syscall-direct 39 0 0 0 0 0 0))))
    (let ((nelisp-aot-compiler-vm-register-functions '((vfp_observer pc)))
          (nelisp-aot-compiler--vm-reg-decisions nil))
      (vmreg-test--emit `(defun vfp_observer (pc) (seq ,body (+ pc 1))))
      (should (equal (cdr (assq 'vfp_observer nelisp-aot-compiler--vm-reg-decisions))
                     '(:decline . observer))))))
