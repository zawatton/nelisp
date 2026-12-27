;;; nemacs-package-fx-admission-test.el --- Exercise installed providers -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'build-nelisp-bootstrap)

(defconst nemacs-package-fx-test--root
  (expand-file-name "../.." (file-name-directory (or load-file-name buffer-file-name))))

;; The binary must be the one the dump was baked with: a cloud checkout's
;; prebuilt target/nelisp can be older than build/nemacs-runtime.dump.
(defun nemacs-package-fx-test--binary ()
  (or (getenv "NELISP_BATCHDUMP_BINARY") "target/nelisp"))

(ert-deftest nemacs-package-fx/native-callee-needs-own-admission ()
  "A native caller alone cannot select a callee's source over bytecode."
  (let* ((form '(defun package-fx-test--callee (a b c d e f)
                 (mapcar (lambda (x) (list a b c d e f x)) nil)))
         (owners (make-hash-table :test #'eq))
         (callees (make-hash-table :test #'eq))
         (nelisp-bootstrap--fx-providers nil))
    (puthash 'package-fx-test--callee t callees)
    (should (equal form (nelisp-bootstrap--preserve-package-definition
                        form owners callees nil)))
    ;; An independently admitted provider is still selected normally.
    (setq form '(defun package-fx-test--callee (x) (1+ x)))
    (setq nelisp-bootstrap--fx-providers '((package-fx-test--callee :replay t)))
    (should (equal `(eval ',form ,lexical-binding)
                   (nelisp-bootstrap--preserve-package-definition
                    form owners callees nil)))))

(ert-deftest nemacs-package-fx/evaluator-cache-keeps-countdown-and-live-environment ()
  "Use the evaluator's callback entry, including misses and later shape changes."
  (let* ((default-directory nemacs-package-fx-test--root)
         (output (generate-new-buffer " *package-fx-evaluator-cache*"))
         (form
          '(progn
             (nemacs-runtime-dump-reinit)
             (let* ((counter (alloc-bytes 8 8))
                    (original (symbol-function 'emacs-parity-misc--notify))
                    (fn (eval
                         `(lambda (package-fx-symbol package-fx-value package-fx-operation package-fx-where)
                            (when (eq package-fx-symbol 'package-fx-cache-value)
                              (let ((package-fx-cache-local 7))
                                (ptr-write-u64 ,counter 0
                                               (if (boundp 'package-fx-cache-local) 1 2))))
                            nil) t))
                    (raw (nelisp--closure-cons fn))
                    (body (nthcdr 3 raw)))
               (unwind-protect
                   (progn
                     (add-variable-watcher 'package-fx-cache-value #'ignore)
                     (fset 'emacs-parity-misc--notify fn)
                     (puthash body 100 nelisp--fx-table)
                     (set 'package-fx-cache-value 0)
                     (unless (= (gethash body nelisp--fx-table) 99)
                       (error "Evaluator cache changed the normal countdown"))
                     (remhash body nelisp--fx-table)
                     (nelisp--fx-register-fn nil raw t)
                     (unless (vectorp (gethash body nelisp--fx-table))
                       (error "Evaluator callback fixture was not admitted"))
                     (dotimes (_ 3) (set 'package-fx-cache-value 1))
                     (unless (= (ptr-read-u64 counter 0) 2)
                       (error "Evaluator callback lost lexical binding"))
                     (setcar (cdr raw) '(package-fx-cache-local t))
                     (set 'package-fx-cache-value 2)
                     (unless (= (ptr-read-u64 counter 0) 1)
                       (error "Evaluator cached a changed declaration environment"))
                     (garbage-collect)
                     (set 'package-fx-cache-value 3)
                     (unless (= (ptr-read-u64 counter 0) 1)
                       (error "Evaluator callback changed after collection")))
                 (fset 'emacs-parity-misc--notify original)
                 (remove-variable-watcher 'package-fx-cache-value #'ignore)))
             (princ "PACKAGE-EVALUATOR-CACHE-PASS\n")
             (kill-emacs 0))))
    (unwind-protect
        (let ((status (call-process (expand-file-name (nemacs-package-fx-test--binary)) nil output nil
                                    "--cold-load-from"
                                    (expand-file-name "build/nemacs-runtime.dump")
                                    "--eval" (prin1-to-string form))))
          (ert-info ((with-current-buffer output (buffer-string)))
            (should (= status 0)))
          (should (equal (with-current-buffer output (buffer-string))
                         "PACKAGE-EVALUATOR-CACHE-PASS\n")))
      (kill-buffer output))))

(ert-deftest nemacs-package-fx/long-declarations-remain-mutation-safe ()
  "Preparing a long declaration environment must still watch later changes."
  (let* ((default-directory nemacs-package-fx-test--root)
         (output (generate-new-buffer " *package-fx-long-environment*"))
         (form
          '(progn
             (nemacs-runtime-dump-reinit)
             (set 'package-fx-long-value 7)
             (let ((environment (list t)))
               (dotimes (i 2500)
                 (push (intern (format "package-fx-marker-%d" i)) environment))
               (let* ((fn (eval '(lambda ()
                                  (let ((package-fx-long-value 3))
                                    (symbol-value 'package-fx-long-value)))
                               environment))
                      (raw (nelisp--closure-cons fn)))
                 (nelisp--fx-register-fn nil raw)
                 (unless (vectorp (gethash (nthcdr 3 raw) nelisp--fx-table))
                   (error "Long declaration fixture was not admitted"))
                 (dotimes (_ 100)
                   (unless (= (funcall fn) 7)
                     (error "Long declaration fixture changed its lexical binding")))
                 ;; Replace the captured environment through the live closure
                 ;; spine, after preparation. The original record retains its
                 ;; old environment and must not be reused for the new shape.
                 (let ((replacement (copy-sequence (nth 1 raw))))
                   (setcar (nthcdr 2000 replacement) 'package-fx-long-value)
                   (setcar (cdr raw) replacement))
                 (unless (= (funcall fn) 3)
                   (error "Prepared entry ignored a changed declaration"))
                 (garbage-collect)
                 (unless (= (funcall fn) 3)
                   (error "Changed declaration was lost across collection"))))
             (princ "PACKAGE-LONG-DECLARATIONS-PASS\n")
             (kill-emacs 0))))
    (unwind-protect
        (let ((status (call-process (expand-file-name (nemacs-package-fx-test--binary)) nil output nil
                                    "--cold-load-from"
                                    (expand-file-name "build/nemacs-runtime.dump")
                                    "--eval" (prin1-to-string form))))
          (ert-info ((with-current-buffer output (buffer-string)))
            (should (= status 0)))
          (should (equal (with-current-buffer output (buffer-string))
                         "PACKAGE-LONG-DECLARATIONS-PASS\n")))
      (kill-buffer output))))

(ert-deftest nemacs-package-fx/captured-callbacks-ready-before-first-call ()
  "Captured callbacks must have valid FX records before either is called."
  (let* ((default-directory nemacs-package-fx-test--root)
         (output (generate-new-buffer " *package-fx-callbacks*"))
         (form
          '(progn
             (nemacs-runtime-dump-reinit)
             (eval '(defun package-fx-ready-factory (package-fx-a package-fx-b)
                      (lambda (package-fx-x)
                        (+ package-fx-a package-fx-b package-fx-x))) t)
             (eval '(defun package-fx-zero-factory ()
                      (lambda (package-fx-x) (1+ package-fx-x))) t)
             (eval '(defun package-fx-deep-factory (a b)
                      (lambda (c) (lambda (x) (+ a b c x)))) t)
             (nelisp--fx-register 'package-fx-deep-factory)
             (nelisp--fx-register 'package-fx-ready-factory)
             (nelisp--fx-register 'package-fx-zero-factory)
             (setq nelisp-bootstrap-fx-provider-names
                   '(package-fx-ready-factory package-fx-zero-factory package-fx-deep-factory))
             (nemacs-runtime-dump--warm-package-fx)
             ;; The image discards compiler IR after all templates are ready.
             (clrhash nelisp--fx-ir-table)
             (let* ((first (package-fx-ready-factory 10 20))
                    (second (package-fx-ready-factory 1 2))
                    (zero (package-fx-zero-factory))
                    (middle (package-fx-deep-factory 1 2))
                    (inner (funcall middle 3)))
               (dolist (callback (list first second zero middle inner))
                 (let* ((raw (nelisp--closure-cons callback))
                        (record (gethash (nthcdr 3 raw) nelisp--fx-table)))
                   (unless (and (vectorp record)
                                (nemacs-runtime-dump--fx-shape-p record raw))
                     (error "Captured callback was not baked: %S" record))))
               (garbage-collect)
               (unless (and (= (funcall first 2) 32)
                            (= (funcall second 4) 7)
                            (= (funcall zero 41) 42)
                            (= (funcall inner 4) 10)
                            (= (funcall first 2) 32))
                 (error "Prepared callbacks lost their binding cells")))
             (princ "PACKAGE-CAPTURED-CALLBACKS-PASS\n")
             (kill-emacs 0))))
    (unwind-protect
        (let ((status (call-process (expand-file-name (nemacs-package-fx-test--binary)) nil output nil
                                    "--cold-load-from"
                                    (expand-file-name (or (getenv "PACKAGE_FX_TEST_DUMP")
                                                          "build/nemacs-runtime.dump"))
                                    "--eval" (prin1-to-string form))))
          (ert-info ((with-current-buffer output (buffer-string)))
            (should (= status 0)))
          (should (equal (with-current-buffer output (buffer-string))
                         "PACKAGE-CAPTURED-CALLBACKS-PASS\n")))
      (kill-buffer output))))

(ert-deftest nemacs-package-fx/explicit-provider-replays-original-definition ()
  "Keep explicit definitions in their source scope, including captured values."
  (let* ((lexical-binding t)
         (nelisp-bootstrap--fx-providers
          '((package-fx-test--explicit closure (t) (x) (+ x 7))))
         (form '(defun package-fx-test--explicit (x) (+ x 7)))
         (owners (make-hash-table :test #'eq))
         (callees (make-hash-table :test #'eq)))
    (should (equal (nelisp-bootstrap--preserve-package-definition
                    form owners callees nil)
                   `(eval ',form t)))
    (let ((scope `(let ((offset 7)) ,form)))
      (should (equal (nelisp-bootstrap--preserve-package-definition
                      scope owners callees nil)
                     `(eval ',scope t))))))

(ert-deftest nemacs-package-fx/host-macro-expander-is-preserved ()
  "A standalone-only macro body must not replace the host compiler's macro."
  (let* ((directory (make-temp-file "package-fx-host-macro-" t))
         (source (expand-file-name "fixture.el" directory))
         (original (symbol-function 'eval-when-compile))
         (byte-compile-warnings nil)
         (nelisp-bootstrap--fx-providers
          '((eval-when-compile macro closure (t) (&rest body)
                              (package-fx-test--standalone-only body)))))
    (unwind-protect
        (progn
          (with-temp-file source
            (insert ";;; -*- lexical-binding: t; -*-\n"
                    "(defmacro eval-when-compile (&rest body) (package-fx-test--standalone-only body))\n"
                    "(eval-when-compile (+ 1 2))\n"))
          (should (nelisp-bootstrap--compile-package
                   source "src/package-fx-test.el"
                   (cons (make-hash-table :test #'eq) (make-hash-table :test #'eq))))
          (should (eq original (symbol-function 'eval-when-compile))))
      (fset 'eval-when-compile original)
      (delete-directory directory t))))

(ert-deftest nemacs-package-fx/held-source-providers-are-warmed ()
  "Copied function cells retain their transitive source admission targets."
  (let* ((file (make-temp-file "package-fx-alias-" nil ".el"))
         (nelisp-bootstrap--fx-providers '((published :replay t))))
    (unwind-protect
        (progn
          (with-temp-file file
            (prin1 '(defalias 'published (symbol-function 'held)) (current-buffer))
            (terpri (current-buffer))
            (prin1 '(defalias 'held (symbol-function 'original)) (current-buffer)))
          (cl-letf (((symbol-function 'nelisp-bootstrap--package-fxir-names)
                     (lambda () (cons (make-hash-table :test #'eq)
                                      (make-hash-table :test #'eq)))))
            (should (equal (sort (nelisp-bootstrap--package-provider-warm-names (list file))
                                 (lambda (a b) (string< (symbol-name a) (symbol-name b))))
                           '(held original published)))))
      (delete-file file))))

(ert-deftest nemacs-package-fx/captured-installers-keep-bytecode ()
  "A scope that the named FX compiler cannot admit keeps normal bytecode."
  (let ((form '(let ((offset 7))
                 (defun package-fx-test--captured (x) (+ offset x)))))
    (should (equal form
                   (nelisp-bootstrap--preserve-package-definition
                    form (make-hash-table :test #'eq)
                    (make-hash-table :test #'eq) nil)))))

(ert-deftest nemacs-package-fx/admission-and-captured-aliases ()
  "Run the real FX compiler, including its unsupported-body bytecode path."
  (let* ((default-directory nemacs-package-fx-test--root)
         (nelisp-bootstrap-repo-root default-directory)
         (directory (make-temp-file "package-fx-" t))
         (source (expand-file-name "fixture.el" directory))
         (output (generate-new-buffer " *package-fx-result*"))
         (byte-compile-warnings nil)
         (nelisp-bootstrap--fx-providers
          '((package-fx-test--supported closure (t) (x) (+ x 7))
            (package-fx-test--record-value closure (t) (object) (aref object 1))
            (package-fx-test--macro macro closure (t) (x) (list '+ x 7))
            (package-fx-test--captured :replay t))))
    (unwind-protect
        (progn
          (with-temp-file source
            (insert ";;; -*- lexical-binding: t; -*-\n"
                    "(defvar package-fx-test--special nil)\n"
                    "(cl-defstruct package-fx-test--record value)\n"
                    "(defmacro package-fx-test--macro (x) (list '+ x 7))\n"
                    "(defvar package-fx-test--expanded (package-fx-test--macro 5))\n"
                    "(package-fx-test--macro 5)\n"
                    "(defun package-fx-test--uses-macro (x) (package-fx-test--macro x))\n"
                    "(defun package-fx-test--supported (x) (+ x 7))\n"
                    "(defun package-fx-test--unused (x) (+ x 99))\n"
                    "(defun package-fx-test--six-capture-factory (a b c d e f) (lambda () (+ a b c d e f)))\n"
                    "(let ((offset 7)) (defun package-fx-test--captured (x) (+ x offset)))\n"
                    "(defun package-fx-test--unsupported (package-fx-test--special) package-fx-test--special)\n"
                    "(defun package-fx-test--redefined (x) (+ x 1))\n"
                    "(defalias 'package-fx-test--alias (symbol-function 'package-fx-test--supported))\n"
                    "(defalias 'package-fx-test--bc-alias (symbol-function 'package-fx-test--unsupported))\n"))
          (should
           (nelisp-bootstrap--compile-package
            source "src/package-fx-test.el"
            (cons (make-hash-table :test #'eq) (make-hash-table :test #'eq))))
          (let ((form
                 `(progn
                    (nemacs-runtime-dump-reinit)
                    (setq nelisp-bootstrap-fx-environments ',(nelisp-bootstrap--fx-environments))
                    (load ,(concat source "c") nil t t)
                    ;; A later definition must survive finalization.
                    (fset 'package-fx-test--redefined (symbol-function 'cdr))
                    (setq nelisp-bootstrap-fx-provider-names
                          '(package-fx-test--supported package-fx-test--record-value package-fx-test--macro package-fx-test--captured))
                    (nemacs-runtime-dump--warm-package-fx)
                    ;; Distinct factories can share a body but have different
                    ;; declaration environments. Admission must validate the
                    ;; record and preserve held function-cell aliases.
                    (let* ((original (nelisp--closure-cons
                                      (symbol-function 'package-fx-test--supported)))
                           (held (nelisp--closure-make
                                  (cons 'closure
                                        (cons '(package-fx-test--declaration t)
                                              (cddr original)))))
                           (raw (nelisp--closure-cons held))
                           (shared (nthcdr 3 raw)))
                      (fset 'package-fx-test--factory held)
                      (fset 'package-fx-test--factory-alias held)
                      (unless (and (eq shared (nthcdr 3 original))
                                   (not (nemacs-runtime-dump--fx-shape-p
                                         (gethash shared nelisp--fx-table) raw)))
                        (error "Factory negative control did not share an incompatible record"))
                      (push 'package-fx-test--factory nelisp-bootstrap-fx-provider-names)
                      (nemacs-runtime-dump--warm-package-fx)
                      (unless (and (not (eq shared (nthcdr 3 raw)))
                                   (eq shared (nthcdr 3 original))
                                   (nemacs-runtime-dump--fx-shape-p
                                    (gethash (nthcdr 3 raw) nelisp--fx-table) raw)
                                   (eq held (symbol-function 'package-fx-test--factory-alias))
                                   (= (package-fx-test--factory-alias 5) 12))
                        (error "Factory admission changed an alias or shared source body")))
                    (let* ((fn (symbol-function 'package-fx-test--supported))
                           (body (nthcdr 3 (nelisp--closure-cons fn))))
                      (unless (and (vectorp (gethash body nelisp--fx-table))
                                   (= (package-fx-test--supported 5) 12)
                                   (= (package-fx-test--captured 5) 12)
                                   (let* ((captured (nelisp--closure-cons
                                                     (symbol-function 'package-fx-test--captured)))
                                          (record (gethash (nthcdr 3 captured) nelisp--fx-table)))
                                     (and (vectorp record)
                                          (nemacs-runtime-dump--fx-shape-p record captured)))
                                   (eq fn (symbol-function 'package-fx-test--alias))
                                   (byte-code-function-p
                                    (symbol-function 'package-fx-test--unsupported))
                                   (byte-code-function-p (symbol-function 'package-fx-test--unused))
                                   (byte-code-function-p
                                    (symbol-function 'package-fx-test--six-capture-factory))
                                   (let ((callback (package-fx-test--six-capture-factory 1 2 3 4 5 6)))
                                     (and (byte-code-function-p callback)
                                          (= (funcall callback) 21)))
                                   (= (package-fx-test--unsupported 42) 42)
                                   (eq (symbol-function 'package-fx-test--unsupported)
                                       (symbol-function 'package-fx-test--bc-alias))
                                   (eq (symbol-function 'package-fx-test--redefined)
                                       (symbol-function 'cdr))
                                   (not (byte-code-function-p
                                         (symbol-function 'package-fx-test--record-value)))
                                   (= (package-fx-test--record-value (make-package-fx-test--record :value 23)) 23)
                                   (equal (macroexpand '(package-fx-test--macro 5)) '(+ 5 7))
                                   (= package-fx-test--expanded 12)
                                   (= (package-fx-test--uses-macro 5) 12))
                        (error "Package provider admission failed: %S"
                               (list :supported-bc (byte-code-function-p fn)
                                     :alias (eq fn (symbol-function 'package-fx-test--alias))
                                     :unsupported-bc (byte-code-function-p (symbol-function 'package-fx-test--unsupported))
                                     :unused-bc (byte-code-function-p (symbol-function 'package-fx-test--unused))
                                     :field-bc (byte-code-function-p (symbol-function 'package-fx-test--record-value))
                                     :macro (macroexpand '(package-fx-test--macro 5))))))
                    (princ "PACKAGE-FX-PASS\n")
                    (kill-emacs 0))))
            (let ((status (call-process
                           (expand-file-name (nemacs-package-fx-test--binary)) nil output nil
                           "--cold-load-from" (expand-file-name "build/nemacs-runtime.dump")
                           "--eval" (prin1-to-string form))))
              (ert-info ((with-current-buffer output (buffer-string)))
                (should (= status 0))))
            (with-current-buffer output
              (should (equal (buffer-string) "PACKAGE-FX-PASS\n")))))
      (kill-buffer output)
      (delete-directory directory t))))

(ert-deftest nemacs-package-fx/used-macro-countdown-enters-catalogue ()
  "The source replay retains a used macro before its countdown expires."
  (let* ((default-directory nemacs-package-fx-test--root)
         (catalogue (make-temp-file "package-fx-catalogue-" nil ".el"))
         (output (generate-new-buffer " *package-fx-catalogue*"))
         (process-environment (copy-sequence process-environment)))
    (unwind-protect
        (progn
          (setenv "NELISP_BOOTSTRAP_FX_OUT" catalogue)
          (let* ((form
                  '(progn
                     (nemacs-runtime-dump-reinit)
                     (eval '(defmacro package-fx-test--pending-macro (x)
                              (list '+ x 7)) t)
                     (let* ((fn (nelisp--closure-cons
                                 (cdr (symbol-function 'package-fx-test--pending-macro))))
                            (body (nthcdr 3 fn)))
                       (puthash body 22 nelisp--fx-table)
                       (remhash body nelisp--fx-pending))
                     (load (or (getenv "NELISP_PACKAGE_FX_TEST_CATALOGUE_SCRIPT")
                               (expand-file-name "tools/ai/bootstrap-fx-providers.el"))
                           nil t t)))
                 (status (call-process
                          (expand-file-name (nemacs-package-fx-test--binary)) nil output nil
                          "--cold-load-from" (expand-file-name "build/nemacs-runtime.dump")
                          "--eval" (prin1-to-string form))))
            (ert-info ((with-current-buffer output (buffer-string)))
              (should (eql status 0))))
          (with-temp-buffer
            (insert-file-contents catalogue)
            (let ((providers (plist-get (read (current-buffer)) :providers)))
              (should (assq 'package-fx-test--pending-macro providers)))))
      (kill-buffer output)
      (delete-file catalogue))))

(ert-deftest nemacs-package-fx/rejected-callback-keeps-bytecode ()
  "A rejected new provider keeps bytecode when it has no existing source owner."
  (let ((nelisp-bootstrap--fx-rejections
         '((fixture . "FX cannot admit: captures 6 > 5")))
        (owners (make-hash-table :test #'eq)))
    (should (equal '(defun fixture (x) x)
                   (nelisp-bootstrap--preserve-package-definition
                    '(defun fixture (x) x) owners nil nil)))))

(ert-deftest nemacs-package-fx/nested-callback-admission ()
  "Probe the real compiler without baking the entire provider catalogue."
  (let ((output (generate-new-buffer " *fx-callback-admission*")))
    (unwind-protect
        (let* ((form
                `(progn
                   (nemacs-runtime-dump-reinit)
                   (load ,(expand-file-name "tools/ai/bootstrap-fx-admission.el"
                                            nemacs-package-fx-test--root) nil t t)
                   (unless
                       (and
                        (equal
                         (nelisp-bootstrap-fx--admission
                          '(closure (t) (a b c d e f)
                                    (mapcar (lambda (x) (list a b c d e f x)) nil)))
                         "FX cannot admit: captures 6 > 5")
                        (null (nelisp-bootstrap-fx--admission
                               '(closure (t) (a)
                                         (mapcar (lambda (x) (+ a x)) nil))))
                        (null (nelisp-bootstrap-fx--admission
                               '(closure (t) (a b)
                                         (lambda (c) (lambda (x) (+ a b c x))))))
                        (null (nelisp-bootstrap-fx--admission
                               '(closure (t) (xs)
                                         (let (matches)
                                           (mapc (lambda (x)
                                                   (setq matches (cons x matches))) xs)
                                           matches)))))
                     (error "Nested callback admission failed"))
                   (princ "CALLBACK-ADMISSION-PASS\n")
                   (kill-emacs 0)))
               (status (call-process
                        (expand-file-name (nemacs-package-fx-test--binary) nemacs-package-fx-test--root)
                        nil output nil "--cold-load-from"
                        (expand-file-name "build/nemacs-runtime.dump" nemacs-package-fx-test--root)
                        "--eval" (prin1-to-string form))))
          (ert-info ((with-current-buffer output (buffer-string)))
            (should (eql status 0)))
          (should (equal (with-current-buffer output (buffer-string))
                         "CALLBACK-ADMISSION-PASS\n")))
      (kill-buffer output))))

(provide 'nemacs-package-fx-admission-test)

(ert-deftest nemacs-package-fx/relative-provider-owner-matches-source ()
  "Saved relative provenance must select the same vendor source provider."
  (let ((nelisp-bootstrap-repo-root nemacs-package-fx-test--root))
    (dolist (file '("vendor/emacs-lisp/emacs-lisp/rx.el"
                    "packages/emacs-lib-core/src/emacs-fileio.el"))
      (should (equal (nelisp-bootstrap--provider-file-key file)
                     (nelisp-bootstrap--provider-file-key
                      (expand-file-name file nelisp-bootstrap-repo-root)))))))
