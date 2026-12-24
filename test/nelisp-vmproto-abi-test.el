;;; nelisp-vmproto-abi-test.el --- calling convention of the fast loop -*- lexical-binding: t; -*-

;; The loop is raw machine code beside compiled code that follows the target's ABI.  On 2026-12-24 the
;; Windows build ran it with System V registers: it interpreted stale memory and the prelude recursed
;; until `max-lisp-eval-depth'.

(require 'ert)
(defconst nelisp-vmproto-abi-test--source
  (expand-file-name "../scripts/nelisp-vmproto.el"
                    (file-name-directory (or load-file-name buffer-file-name))))
(load nelisp-vmproto-abi-test--source nil t t)

(defun nelisp-vmproto-abi-test--text (abi)
  (cdr (assq 'text (plist-get (nelisp-vmproto-abi-test--plist abi) :sections))))

(defun nelisp-vmproto-abi-test--plist (abi)
  (let ((unit (nelisp-vmproto-unit abi)))
    (if (keywordp (car-safe unit)) unit (cdr unit))))

(defun nelisp-vmproto-abi-test--count (needle text)
  (let ((start 0) (n 0) (case-fold-search nil))
    (while (setq start (string-search needle text start))
      (setq n (1+ n) start (1+ start)))
    n))

(ert-deftest nelisp-vmproto-abi-win64-moves-arguments ()
  (let ((text (nelisp-vmproto-abi-test--text 'win64))
        (calls (nelisp-vmproto-abi-test--count
                "vmp-call-sym \""
                (with-temp-buffer
                  (insert-file-contents nelisp-vmproto-abi-test--source) (buffer-string)))))
    ;; Entry: rdi <- rcx, rsi <- rdx, rdx <- r8, rcx <- r9, then r8 and r9 from the stack.
    (should (string-prefix-p
             (unibyte-string #x48 #x89 #xcf #x48 #x89 #xd6 #x4c #x89 #xc2 #x4c #x89 #xc9) text))
    ;; Every call: r9 <- rcx, r8 <- rdx, rdx <- rsi, rcx <- rdi, call.
    (let ((moves (unibyte-string #x49 #x89 #xc9 #x49 #x89 #xd0 #x48 #x89 #xf2 #x48 #x89 #xf9 #xe8)))
      (should (>= (nelisp-vmproto-abi-test--count moves text) (max 1 calls)))
      (should (= 0 (nelisp-vmproto-abi-test--count
                    moves (nelisp-vmproto-abi-test--text 'sysv)))))))

(ert-deftest nelisp-vmproto-abi-default-is-sysv ()
  (should (equal (nelisp-vmproto-abi-test--text nil) (nelisp-vmproto-abi-test--text 'sysv))))

(ert-deftest nelisp-vmproto-abi-aarch64-has-no-x86-code ()
  (should (equal "" (nelisp-vmproto-abi-test--text 'aapcs64)))
  (should (= 0 (aref (cdr (assq 'data (plist-get (nelisp-vmproto-abi-test--plist 'aapcs64) :sections))) 0)))
  (should-error (nelisp-vmproto-unit 'other)))

(provide 'nelisp-vmproto-abi-test)
;;; nelisp-vmproto-abi-test.el ends here
