;;; ir-ldn1-row.el --- First suffixless native load in a fresh process -*- lexical-binding: t; -*-

(defvar nelisp-load-eln-swap)

(defun selfgate-ldn1 (n)
  "Load the native fixture once when N is 1, with no warm-up load."
  (let* ((root (getenv "SELFGATE_LDSWDIR"))
         (user-emacs-directory (expand-file-name "~/.emacs.d/"))
         (native-comp-eln-load-path (list (expand-file-name "eln/" root)))
         (nelisp-load-eln-swap t)
         (base (expand-file-name "ncp-only" root)))
    (unless (memq n '(0 1)) (error "ldn1 requires N of 0 or 1"))
    (when (= n 1)
      (load base nil t)
      (let ((native (subr-native-elisp-p (symbol-function 'ncp-only))))
        (unless (and (eql (ncp-only) 42)
                     (eq native (fboundp 'emacs-load--find-eln)))
          (error "Unexpected ldn1 load tier: %S" native))
        (princ (if native "LDN1-NATIVE\n" "LDN1-BYTECODE\n"))))
    (princ "IR-ROW-COMPLETE\n")))
