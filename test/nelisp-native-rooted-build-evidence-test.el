;;; nelisp-native-rooted-build-evidence-test.el --- Active input capture controls -*- lexical-binding: t; -*-
(require 'ert)
(require 'nelisp-native-rooted-build-evidence)

(ert-deftest nelisp-root-unit-metadata-sharing-is-lossless-and-stable ()
  (let* ((name (make-string 1000 ?x))
         (unit (list :name "sharing.o" :sections (list (cons 'text (unibyte-string 195)))
                     :symbols (list (list :name name :value 0))
                     :relocs (make-list 100 (list :symbol name :offset 0))))
         (print-circle nil)
         (reread (car (read-from-string (prin1-to-string unit))))
         (encoded (nelisp-native-rooted-build-evidence-unit-string unit))
         (decoded (car (read-from-string encoded))))
    (should (equal encoded (nelisp-native-rooted-build-evidence-unit-string reread)))
    (should (equal (plist-get decoded :symbols) (plist-get unit :symbols)))
    (should (equal (plist-get decoded :relocs) (plist-get unit :relocs)))
    (should (equal (plist-get decoded :sections) '((text :nelisp-cache-bytes-hex "c3"))))
    (should (string-match-p "(text :nelisp-cache-bytes-hex \"c3\"" encoded))
    (should (< (length encoded) 10000))))

(ert-deftest nelisp-root-unit-equal-sections-remain-scanner-literals ()
  (let* ((bytes (unibyte-string 195))
         (unit (list :name "same.o" :sections
                     (list (cons 'text bytes) (cons 'rodata bytes))
                     :symbols nil :relocs nil))
         (encoded (nelisp-native-rooted-build-evidence-unit-string unit)))
    (dolist (name '(text rodata))
      (should (string-match-p
               (format "(%s :nelisp-cache-bytes-hex \"c3\"" name) encoded)))
    (should (equal (plist-get (car (read-from-string encoded)) :sections)
                   '((text :nelisp-cache-bytes-hex "c3")
                     (rodata :nelisp-cache-bytes-hex "c3"))))))

(defun nelisp-native-rooted-build-evidence-test--units ()
  (list (list :name "rootstack.o" :sections (list (cons 'text (unibyte-string 195)))
              :symbols (list (list :name "ticket" :value 0 :section 'text :bind 'global :type 'func))
              :relocs nil)
        (list :name "arena-base.o" :sections (list (cons 'bss 4096))
              :symbols (list (list :name "nl_arena_base" :value 0 :section 'bss :bind 'global :type 'object)))))

(ert-deftest nelisp-root-active-build-captures-units-and-refuses-stale-output ()
  (let* ((root (make-temp-file "root-active-build-" t))
         (builder (expand-file-name "builder.el" root))
         (output (expand-file-name "generation" root)))
    (unwind-protect
        (progn
          (with-temp-file builder (insert ";;; Genuine test build source\n"))
          (let* ((result (nelisp-native-rooted-build-evidence-write
                          (nelisp-native-rooted-build-evidence-test--units) builder root output))
                 (manifest (json-read-file (plist-get result :manifest))))
            (should (equal (alist-get 'builder-source manifest) "builder.el"))
            (should (= (length (alist-get 'units manifest)) 2))
            (should-error (nelisp-native-rooted-build-evidence-write
                           (nelisp-native-rooted-build-evidence-test--units) builder root output))))
      (delete-directory root t))))

(ert-deftest nelisp-root-active-build-refuses-missing-duplicate-and-changing-source ()
  (let* ((root (make-temp-file "root-active-negative-" t))
         (builder (expand-file-name "builder.el" root))
         (output (expand-file-name "generation" root))
         (original (symbol-function 'nelisp-native-rooted-build-evidence-source-hash)))
    (unwind-protect
        (progn
          (should-error (nelisp-native-rooted-build-evidence-write
                         (nelisp-native-rooted-build-evidence-test--units) builder root output))
          (with-temp-file builder (insert ";;; Original builder\n"))
          (let* ((units (nelisp-native-rooted-build-evidence-test--units))
                 (duplicate (copy-tree (car units))))
            (plist-put duplicate :name "duplicate.o")
            (should-error (nelisp-native-rooted-build-evidence-write
                           (cons duplicate units) builder root output)))
          (delete-directory output t)
          (let ((changed nil))
            (cl-letf (((symbol-function 'nelisp-native-rooted-build-evidence-source-hash)
                       (lambda (path limit)
                         (let ((digest (funcall original path limit)))
                           (when (and (equal path builder) (not changed))
                             (setq changed t)
                             (with-temp-file builder (insert ";;; Changed builder\n")))
                           digest))))
              (should-error (nelisp-native-rooted-build-evidence-write
                             (nelisp-native-rooted-build-evidence-test--units) builder root output))))
          (should-not (file-exists-p (expand-file-name "active-build.json" output))))
      (delete-directory root t))))
