;;; nelisp-standalone-split-unit-test.el --- split unit compile and import key -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'nelisp-standalone-build)

(defconst nelisp-split-test--source
  '(seq (defun nl_split_add (a b) (+ a b))
        (defun nc_1 (x) (nl_split_add x (nc_d_9 x)))
        (defun nc_2 (x) (if (< x 3) (nl_split_add x 2) (nl_split_add 1 x)))
        (defun nc_3 (x) (let* ((y x)) (while (> y 0) (setq y (- y 1))) y))
        (defun nc_4 (x) (nl_split_add (nc_resolve x) 4))
        (defun nc_resolve (id) (if (= id 1) (addr-of nc_1) (addr-of nc_4)))))

(defun nelisp-split-test--merged (n)
  (nelisp-standalone--split-merge
   "split.o"
   (cl-loop for k below n
            collect (nelisp-standalone--split-part
                     "split.o" nelisp-split-test--source "\\`nc_[0-9]+\\'" k n))))

(defmacro nelisp-split-test--with-target (target &rest body)
  (declare (indent 1))
  `(let ((process-environment
          (cons (concat "NELISP_STANDALONE_TARGET=" ,target) process-environment)))
     ,@body))

(ert-deftest nelisp-standalone-split-unit-equals-single-compile ()
  (dolist (target '("linux-x86_64" "windows-x86_64" "linux-aarch64"))
    (nelisp-split-test--with-target target
      (let ((single (nelisp-standalone--compile-to-unit
                     "split.o" nelisp-split-test--source)))
        (dolist (n '(2 3 4 6))
          (ert-info ((format "%s parts=%d" target n))
            (should (equal (nelisp-split-test--merged n) single))))))))

(ert-deftest nelisp-standalone-split-slice-keeps-order ()
  (let (names)
    (dotimes (k 3)
      (let ((cut (nelisp-standalone--split-slice
                  nelisp-split-test--source "\\`nc_[0-9]+\\'" k 3)))
        (dolist (form (cdr (car cut)))
          (when (eq t (gethash (symbol-name (cadr form)) (cdr cut)))
            (push (cadr form) names)))))
    (should (equal (nreverse names)
                   (mapcar #'cadr (cdr nelisp-split-test--source))))))

(ert-deftest nelisp-standalone-split-part-file-and-fallback ()
  "A missing or differently keyed part compiles in the build."
  (let* ((dir (make-temp-file "nelisp-split-" t))
         (cache (expand-file-name "split.o.0a.unit" dir))
         (nelisp-standalone--split-units '(("split.o" . "\\`nc_[0-9]+\\'")))
         (single (nelisp-standalone--compile-to-unit
                  "split.o" nelisp-split-test--source))
         (chunk (nelisp-standalone--split-part
                 "split.o" nelisp-split-test--source "\\`nc_[0-9]+\\'" 1 3)))
    (unwind-protect
        (cl-letf (((symbol-function 'nelisp-standalone--prewarm-wait) #'ignore))
          (nelisp-standalone--split-write (concat cache ".part1of3") "0a1b" chunk)
          (let ((read (nelisp-standalone--split-read (concat cache ".part1of3") "0a1b")))
            ;; Labels are uninterned, so compare what does not hold them.
            (dolist (key '(:names :bytes :relocs :stackmap))
              (should (equal (plist-get read key) (plist-get chunk key))))
            (should (= (length (plist-get read :labels))
                       (length (plist-get chunk :labels))))
            ;; A part read back from its file merges like a fresh one.
            (should (equal (nelisp-standalone--split-merge
                            "split.o"
                            (list (nelisp-standalone--split-part
                                   "split.o" nelisp-split-test--source
                                   "\\`nc_[0-9]+\\'" 0 3)
                                  read
                                  (nelisp-standalone--split-part
                                   "split.o" nelisp-split-test--source
                                   "\\`nc_[0-9]+\\'" 2 3)))
                           single)))
          (should-not (nelisp-standalone--split-read (concat cache ".part1of3") "ffff"))
          ;; Part 2 is absent (failed child).
          (should (equal (nelisp-standalone--split-assemble
                          "split.o" "split.o" nelisp-split-test--source cache "0a1b" 3)
                         single))
          (should-not (file-exists-p (concat cache ".part1of3"))))
      (delete-directory dir t))))

(ert-deftest nelisp-standalone-split-prewarm-list ()
  (let ((process-environment (cons "NELISP_STANDALONE_JOBS=4" process-environment)))
    (let ((list (nelisp-standalone--prewarm-unit-list)))
      (should (equal (seq-take list 3)
                     '("applyfn-reader.o" "fxir-native.o#1of3" "fxir-native.o#2of3")))
      (should-not (member "fxir-native.o" list))))
  (let ((process-environment (cons "NELISP_STANDALONE_JOBS=2" process-environment)))
    (should (member "fxir-native.o" (nelisp-standalone--prewarm-unit-list)))))

(ert-deftest nelisp-standalone-inline-import-key-reachable-only ()
  (let* ((source '(seq (defun f (x) (nl_seq (nl_a x) (nl_big x)))))
         (lib (lambda (a b c private &optional big)
                (list (list :source
                            `(seq (defun nl_a (x) (nl_b x))
                                  (defun nl_b (x) (+ x ,b))
                                  (defun nl_diag (x) (+ x ,c))
                                  (defun nl_c (x) ,a)
                                  ;; Too many nodes to inline: only its head counts.
                                  (defun nl_big (x)
                                    (+ ,(or big 0) ,@(make-list 200 '(nl_c x)))))
                            :private private))))
         (key (lambda (imports)
                (let ((nelisp-standalone--inline-import-sources imports))
                  (nelisp-standalone--unit-cache-key source))))
         (base (funcall key (funcall lib 0 1 2 nil))))
    ;; Unreachable definitions and their private flags do not matter.
    (should (equal base (funcall key (funcall lib 5 1 7 '(nl_diag)))))
    (should (equal base (funcall key (funcall lib 0 1 2 nil 9))))
    ;; A transitively reachable body or private flag does.
    (should-not (equal base (funcall key (funcall lib 0 3 2 nil))))
    (should-not (equal base (funcall key (funcall lib 0 1 2 '(nl_b)))))))

(provide 'nelisp-standalone-split-unit-test)
;;; nelisp-standalone-split-unit-test.el ends here
