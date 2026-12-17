;;; nelisp-f1-platform-bytecode-test.el --- target helper portability -*- lexical-binding: t; -*-
;; The test exercises the production selector with a controlled target name.
;; Its known-bad selector below spells out the previous filter so the
;; portability assertion is proven to reject the surviving builtin blob.

(require 'ert)
(require 'cl-lib)
(require 'nelisp-standalone-build)

(defvar alloc1-f1-platform--current-target nil)
(defconst alloc1-f1-platform--base-helpers
  nelisp-standalone--applyfn-bytecode-helpers)

(defconst alloc1-f1-platform--builtin-address-form
  '(let* ((builtin-name-bytes (alloc-bytes 8 8)))
     (seq (ptr-write-u64 builtin-name-bytes 0 31078196194145634)
          builtin-name-bytes)))

(defconst alloc1-f1-platform--name-data-symbols
  '(wf_bytecode_name_equal_bytes wf_bytecode_builtin_name_bytes))

(defun alloc1-f1-platform--targeted-data-forms (tree)
  (cond
   ((atom tree) nil)
   ((and (memq (car-safe tree) '(data-blob data-addr))
         (memq (cadr tree) alloc1-f1-platform--name-data-symbols))
    (list tree))
   (t (append (alloc1-f1-platform--targeted-data-forms (car tree))
              (alloc1-f1-platform--targeted-data-forms (cdr tree))))))

(defun alloc1-f1-platform--tree-count (needle tree)
  (if (equal needle tree)
      1
    (if (consp tree)
        (+ (alloc1-f1-platform--tree-count needle (car tree))
           (alloc1-f1-platform--tree-count needle (cdr tree)))
      0)))

(defun alloc1-f1-platform--one-form (forms type name)
  (let ((matches (cl-remove-if-not
                  (lambda (form)
                    (and (eq (car-safe form) type)
                         (eq (cadr form) name)))
                  forms)))
    (unless (= (length matches) 1)
      (error "Expected one %s form for %s, got %d" type name (length matches)))
    (car matches)))

(defun alloc1-f1-platform--u64le-ascii (text)
  (let ((bytes (append (string-to-list text) '(0)))
        (value 0)
        (index 0))
    (dolist (byte bytes value)
      (setq value (logior value (ash byte (* index 8)))
            index (1+ index)))))

(defun alloc1-f1-platform--form (helpers name)
  (alloc1-f1-platform--one-form helpers 'defun name))

(defun alloc1-f1-platform--expected-nonlinux-helpers ()
  (let* ((without-linux-name-data
          (cl-remove-if
           (lambda (form)
             (memq (cadr form) '(wf_bytecode_name_equal_bytes
                                 wf_bytecode_builtin_name_bytes
                                 wf_bytecode_name_equal_addr)))
           alloc1-f1-platform--base-helpers))
         (portable-forms
          (mapcar
           (lambda (form)
             (cl-subst alloc1-f1-platform--builtin-address-form
                       '(data-addr wf_bytecode_builtin_name_bytes)
                       form :test #'equal))
           without-linux-name-data)))
    (cons '(defun wf_bytecode_name_equal_addr ()
             (let* ((b (alloc-bytes 8 8)))
               (seq (ptr-write-u64 b 0 465491554661) b)))
          portable-forms)))

(defun alloc1-f1-platform--assert-portable (helpers)
  (let ((references (alloc1-f1-platform--targeted-data-forms helpers)))
    (when references
      (error "targeted readonly blob/data-addr survived: %S" references)))
  (let ((equal-helper
         (alloc1-f1-platform--form helpers 'wf_bytecode_name_equal_addr))
        (call-helper
         (alloc1-f1-platform--form helpers 'wf_bytecode_call_named_value_scratch)))
    (unless (and (= 465491554661
                    (alloc1-f1-platform--u64le-ascii "equal"))
                 (= 31078196194145634
                    (alloc1-f1-platform--u64le-ascii "builtin")))
      (error "little-endian target name constants do not match their bytes"))
    (unless (equal equal-helper
                   '(defun wf_bytecode_name_equal_addr ()
                      (let* ((b (alloc-bytes 8 8)))
                        (seq (ptr-write-u64 b 0 465491554661) b))))
      (error "equal fallback bytes/arity changed: %S" equal-helper))
    (unless (equal (nth 2 call-helper)
                   (nth 2 (alloc1-f1-platform--form
                           alloc1-f1-platform--base-helpers
                           'wf_bytecode_call_named_value_scratch)))
      (error "builtin fallback helper arity changed"))
    (unless (and (= (alloc1-f1-platform--tree-count
                     alloc1-f1-platform--builtin-address-form call-helper)
                    1)
                 (alloc1-f1-platform--tree-count
                  '(nl_alloc_symbol_cached builtin-name 7 builtin-sym)
                  call-helper))
      (error "builtin bytes write or 7-byte name call changed")))
  t)

(defun alloc1-f1-platform--invoke (function target)
  (let ((alloc1-f1-platform--current-target target))
    (cl-letf (((symbol-function 'nelisp-standalone-arena-rewrite-target)
               (lambda () alloc1-f1-platform--current-target)))
      (funcall function))))

(defun alloc1-f1-platform--known-bad-target-helper ()
  "Reproduce the old non-Linux filter that removed only the equal blob."
  (if (eq (nelisp-standalone-arena-rewrite-target) 'linux-x86_64)
      alloc1-f1-platform--base-helpers
    (cons '(defun wf_bytecode_name_equal_addr ()
             (let* ((b (alloc-bytes 8 8)))
               (seq (ptr-write-u64 b 0 465491554661) b)))
          (cl-remove-if
           (lambda (form)
             (memq (cadr form) '(wf_bytecode_name_equal_bytes
                                 wf_bytecode_name_equal_addr)))
           alloc1-f1-platform--base-helpers))))

(ert-deftest alloc1-f1-linux-bytecode-helpers-are-ast-identical ()
  (should (equal (alloc1-f1-platform--invoke
                  #'nelisp-standalone--target-bytecode-helpers
                  'linux-x86_64)
                 alloc1-f1-platform--base-helpers)))

(ert-deftest alloc1-f1-other-targets-have-inline-name-data ()
  (dolist (target '(windows-x86_64 macos-aarch64 linux-aarch64))
    (let ((helpers (alloc1-f1-platform--invoke
                    #'nelisp-standalone--target-bytecode-helpers target)))
      (should (alloc1-f1-platform--assert-portable helpers))
      (should (equal helpers
                     (alloc1-f1-platform--expected-nonlinux-helpers)))
      (should-not (cl-find 'wf_bytecode_builtin_name_addr
                           helpers :key #'cadr))
      (should (= (alloc1-f1-platform--tree-count
                  alloc1-f1-platform--builtin-address-form
                  (alloc1-f1-platform--form
                   helpers 'wf_bytecode_call_named_value_scratch))
                 1)))))

(ert-deftest alloc1-f1-pre-fix-filter-is-rejected-by-the-same-assertion ()
  (should (functionp (symbol-function 'alloc1-f1-platform--known-bad-target-helper)))
  (dolist (target '(windows-x86_64 macos-aarch64 linux-aarch64))
    (let ((failure
           (should-error
            (alloc1-f1-platform--assert-portable
             (alloc1-f1-platform--invoke
              #'alloc1-f1-platform--known-bad-target-helper target))
            :type 'error)))
      (should (string-match-p
               "targeted readonly blob/data-addr survived"
               (error-message-string failure))))))

;; Run with the normal test-one harness after the selector is promoted.

(provide 'nelisp-f1-platform-bytecode-test)
