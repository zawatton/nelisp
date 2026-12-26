;;; nelisp-standalone-extern-stubs-test.el --- one relocation per repeated extern  -*- lexical-binding: t; -*-

;;; Commentary:
;; The native unit's metadata holds one entry per relocation, so its repeated
;; extern calls share a `jmp' / `b' stub that carries the only one.

;;; Code:

(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path
             (expand-file-name "../scripts" (file-name-directory
                                             (or load-file-name buffer-file-name))))
(require 'nelisp-standalone-build)

(defun nelisp-standalone-extern-stubs-test--x86 (unit)
  "Return the link unit UNIT built from x86-64 calls to three externs."
  (let ((buf (nelisp-asm-x86_64-make-buffer 'sysv)))
    (nelisp-asm-x86_64-define-label buf 'f)
    (dolist (sym '(foo bar foo nl_sym_sid foo nl_sym_sid))
      (nelisp-asm-x86_64--append-bytes buf (unibyte-string #xE8))
      (nelisp-asm-x86_64-emit-reloc buf 'plt32 sym -4)
      (nelisp-asm-x86_64--append-bytes buf (unibyte-string 0 0 0 0)))
    (nelisp-standalone--unit-from-buffer unit buf 'x86_64 nil nil '("f"))))

(defun nelisp-standalone-extern-stubs-test--names (unit)
  "Return the relocated symbol names of UNIT, sorted."
  (sort (mapcar (lambda (r) (format "%s" (plist-get r :symbol)))
                (plist-get unit :relocs))
        #'string<))

(ert-deftest nelisp-standalone-extern-stubs-x86-one-relocation-per-extern ()
  (let* ((unit (nelisp-standalone-extern-stubs-test--x86 "fxir-native.o"))
         (text (cdr (assq 'text (plist-get unit :sections)))))
    (should (equal (nelisp-standalone-extern-stubs-test--names unit)
                   '("bar" "foo" "nl_sym_sid" "nl_sym_sid")))
    ;; Six calls, then one stub: only `foo' repeats and is not hot.
    (should (= (length text) 35))
    (should (= (aref text 30) #xE9))
    ;; Every call of `foo' lands on the stub.
    (dolist (site '(0 10 20))
      (should (= (+ site 5 (aref text (1+ site))) 30)))
    (let ((stub (cl-find "foo" (plist-get unit :relocs) :test #'equal
                         :key (lambda (r) (format "%s" (plist-get r :symbol))))))
      (should (= (plist-get stub :offset) 31))
      (should (eq (plist-get stub :type) 'plt32)))))

(ert-deftest nelisp-standalone-extern-stubs-other-units-keep-direct-calls ()
  (let ((unit (nelisp-standalone-extern-stubs-test--x86 "other.o")))
    (should (= (length (plist-get unit :relocs)) 6))
    (should (= (length (cdr (assq 'text (plist-get unit :sections)))) 30))))

(ert-deftest nelisp-standalone-extern-stubs-arm64-one-relocation-per-extern ()
  (let ((buf (nelisp-asm-arm64-make-buffer)))
    (setq buf (nelisp-asm-arm64-define-label buf 'f))
    (dolist (sym '(foo foo bar))
      (setq buf (nelisp-asm-arm64-bl buf sym)))
    (let* ((unit (nelisp-standalone--unit-from-buffer
                  "fxir-native.o" buf 'aarch64 nil nil '("f")))
           (text (cdr (assq 'text (plist-get unit :sections)))))
      (should (equal (nelisp-standalone-extern-stubs-test--names unit)
                     '("bar" "foo")))
      (should (= (length text) 16))
      ;; `bl' +12 and +8 reach the `b' stub after the three calls.
      (should (= (aref text 0) 3))
      (should (= (aref text 4) 2))
      (should (= (aref text 15) #x14)))))

(provide 'nelisp-standalone-extern-stubs-test)

;;; nelisp-standalone-extern-stubs-test.el ends here
