;;; ir-ldsw-row.el --- Warm suffixless native load fixture -*- lexical-binding: t; -*-
;; Rows compile their loops at run time.  The saved image has GNU's nil
;; default, which would turn every loop variable into a dynamic one.
(setq-default lexical-binding t)

(defvar nelisp-load-eln-swap)
(declare-function pcf-ir-request nil (which))

(defun selfgate-ldsw-prepare ()
  "Byte- and native-compile the load fixture outside Callgrind."
  (let* ((root (getenv "SELFGATE_LDSWDIR"))
         (user-emacs-directory (expand-file-name "~/.emacs.d/"))
         (native-comp-eln-load-path (list (expand-file-name "eln/" root)))
         (source (expand-file-name "ncp-only.el" root)))
    (require 'nelisp-comp)
    (unless (nelisp-comp--initialize-backend)
      (error "ldsw requires the NeLisp native compiler"))
    (require 'bytecomp)
    (write-region ";;; -*- lexical-binding: t -*-\n(defun ncp-only () 42)\n"
                  nil source nil 'silent)
    (unless (byte-compile-file source) (error "ldsw byte compilation failed"))
    (let ((eln (native-compile source)))
      (set-file-times (concat source "c") '(26000 0))
      (set-file-times eln '(26000 1))
      (make-directory (expand-file-name comp-native-version-dir
                                        (expand-file-name "miss/" root)) t))))

(defun selfgate-ldsw (n)
  "Load the suffixless native fixture N times after warming the load path.
SELFGATE_LDSW_MODE can select `no-cache' or `miss' for the other paths."
  (let* ((root (getenv "SELFGATE_LDSWDIR"))
         (user-emacs-directory (expand-file-name "~/.emacs.d/"))
         (mode (getenv "SELFGATE_LDSW_MODE"))
         (nelisp-load-eln-swap t)
         (native-comp-eln-load-path
          (list (expand-file-name (cond ((equal mode "no-cache") "absent/")
                                        ((equal mode "miss") "miss/")
                                        (t "eln/")) root)))
         (base (expand-file-name "ncp-only" root)))
    (load base nil t)
    ;; Count the same N warm loads after backend/module initialization.
    ;; Whole-process subtraction magnifies small cold-start differences.
    (when (fboundp 'pcf-ir-request) (pcf-ir-request 0))
    (dotimes (_ n) (load base nil t))
    (when (fboundp 'pcf-ir-request) (pcf-ir-request 1))
    (unless (eql (ncp-only) 42) (error "ldsw fixture failed"))
    (let ((native (subr-native-elisp-p (symbol-function 'ncp-only))))
      (unless (eq native (and (not (member mode '("no-cache" "miss")))
                              (fboundp 'emacs-load--find-eln)))
        (error "Unexpected ldsw load tier: %S" native))
      (princ (if native "LDSW-NATIVE\n" "LDSW-BYTECODE\n")))
    (princ "IR-ROW-COMPLETE\n")))
