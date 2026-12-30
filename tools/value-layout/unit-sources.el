;;; unit-sources.el --- Source of every runtime unit, without compiling -*- lexical-binding: t; -*-

;; emacs --batch -Q -L lisp -L src -L scripts -l tools/value-layout/unit-sources.el OUT [raw]
;;
;; Replays the reader build with every compilation stubbed (the prewarm child's
;; mode, about a minute) and writes one line per definition:
;;   ;; UNIT, then each form of that unit.
;; By default the forms are what the compiler gets, so two trees that write equal
;; files build equal machine code. On builds with authenticated prelink
;; evidence, set NELISP_UNIT_SOURCES_FULL_BUILD=1 and
;; NELISP_STANDALONE_READER_OUTPUT to a scratch binary. The prewarm stubs
;; have no function owners for the prelink closure.
;; With `raw' the value-word forms (Doc 252)
;; stay, for `word-forms.py list OUT': that also sees code which helper
;; functions generate.

(setq load-prefer-newer t max-lisp-eval-depth 100000)
(setenv "NELISP_READER_DYNAMIC" "1")
(setenv "NELISP_STANDALONE_TARGET" (or (getenv "NELISP_STANDALONE_TARGET") "linux-x86_64"))
(let* ((out (expand-file-name (pop command-line-args-left)))
       (raw (equal (pop command-line-args-left) "raw"))
       (buffer (generate-new-buffer " *units*"))
       (print-length nil) (print-level nil) (print-gensym nil) (print-circle nil)
       (coding-system-for-write 'utf-8-unix))
  (unless (getenv "NELISP_UNIT_SOURCES_FULL_BUILD")
    (setenv "NELISP_STANDALONE_READER_OUTPUT" (make-temp-name "/tmp/unit-sources-")))
  (load "nelisp-standalone-build" nil t)
  (when raw
    ;; Only generators see the forms; what really compiles is lowered.
    (defvar unit-sources-compiling nil)
    (advice-add 'nelisp-value-layout-lower :around
                (lambda (lower source)
                  (if unit-sources-compiling (funcall lower source) source)))
    (dolist (f '(nelisp-aot-compiler--prepare-source nelisp-standalone--compile-to-unit))
      (advice-add f :around
                  (lambda (f &rest args)
                    (let ((unit-sources-compiling t)) (apply f args))))))
  (advice-add 'nelisp-standalone--cached-unit :before
              (lambda (name source &rest _)
                (let ((forms (cdr (nelisp-standalone--abi-box-split-source source))))
                  (with-current-buffer buffer
                    (insert ";; " name "\n" (if raw "'(seq\n" ""))
                    (dolist (form forms) (prin1 form buffer) (insert "\n"))
                    (when raw (insert ")\n"))))))
  (if (getenv "NELISP_UNIT_SOURCES_FULL_BUILD")
      (nelisp-standalone-build-reader)
    (condition-case err
        (nelisp-standalone--prewarm-child-main "no-such-unit.o")
      (error (message "replay ended: %s" (error-message-string err)))))
  (with-current-buffer buffer
    (write-region (point-min) (point-max) out nil 'silent)
    (message "units=%d bytes=%d" (count-matches "^;; .*\\.o$" (point-min) (point-max))
             (buffer-size))))
