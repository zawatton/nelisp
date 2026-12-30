;;; nelisp-windows-monotonic-test.el --- Win64 performance counter tests -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'nelisp-standalone-build)

(defconst nelisp-windows-monotonic-test--dir
  (file-name-directory (or load-file-name buffer-file-name)))

(ert-deftest nelisp-windows-monotonic-unit-relocations ()
  (cl-letf (((symbol-function 'nelisp-standalone-arena-rewrite-target)
             (lambda () 'windows-x86_64)))
    (let* ((unit (nelisp-standalone--float-time-unit))
           (symbols (plist-get unit :symbols))
           (mono (cl-find "nl_os_monotonic_ns" symbols :test #'equal
                          :key (lambda (s) (plist-get s :name))))
           (offset (plist-get mono :value))
           (frequency (cl-find "nl_os_monotonic_frequency" symbols :test #'equal
                               :key (lambda (s) (plist-get s :name)))))
      (should (eq (plist-get frequency :section) 'data))
      (should (equal (cdr (assq 'data (plist-get unit :sections))) (make-string 8 0)))
      (dolist (spec '((#x0b pc32 "nl_os_monotonic_frequency")
                      (#x19 plt32 "QueryPerformanceFrequency")
                      (#x27 plt32 "QueryPerformanceCounter")))
        (should (member (list :offset (+ offset (nth 0 spec)) :type (nth 1 spec)
                              :symbol (nth 2 spec) :addend 0 :section 'text)
                        (plist-get unit :relocs))))
      (dolist (name '("QueryPerformanceFrequency" "QueryPerformanceCounter"))
        (should (member name (cdr (assoc "KERNEL32.dll"
                                         (nelisp-standalone--reader-pe-imports)))))))))

(ert-deftest nelisp-windows-monotonic-aarch64-imports-unchanged ()
  (cl-letf (((symbol-function 'nelisp-standalone-arena-rewrite-target)
             (lambda () 'windows-aarch64)))
    (should (equal (nelisp-standalone--reader-pe-imports)
                   nelisp-standalone--windows-reader-imports))
    (should (equal (nelisp-standalone--monotonic-ns-text)
                   (unibyte-string #x31 #xc0 #xc3)))))

(ert-deftest nelisp-windows-monotonic-machine-arithmetic ()
  (skip-unless (and (eq system-type 'gnu/linux)
                    (string-prefix-p "x86_64" system-configuration)
                    (executable-find "cc")))
  (let* ((dir (make-temp-file "clock-probe-" t))
         (code (expand-file-name "clock.bin" dir))
         (probe (expand-file-name "clock-probe" dir)))
    (unwind-protect
        (cl-letf (((symbol-function 'nelisp-standalone-arena-rewrite-target)
                   (lambda () 'windows-x86_64)))
          (let ((coding-system-for-write 'no-conversion))
            (write-region (nelisp-standalone--monotonic-ns-text) nil code nil 'silent))
          (with-temp-buffer
            (should (equal 0 (call-process "cc" nil t nil "-O2" "-Wall" "-Werror"
                                           (expand-file-name "monotonic-win64-probe.c"
                                                             nelisp-windows-monotonic-test--dir)
                                           "-o" probe)))
            (should (equal 0 (call-process probe nil t nil code)))))
      (delete-directory dir t))))
