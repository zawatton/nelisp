;;; Capture the Windows runtime units once. -*- lexical-binding: t; -*-
;; Writes OUTPUT/runtime-capture.eld, (UNITS . IMPORTS) as the PE linker
;; receives them, and OUTPUT/nelisp.exe, the stock reader linked from the very
;; same units and stamped with its build digest.  Run with
;; NELISP_STANDALONE_TARGET=windows-x86_64.  NELISP_RUNTIME_CAPTURE_SMALL=1
;; replaces the reader by one tiny unit to check the capture path itself.
(require 'nelisp-standalone-build)

(let* ((output (or (getenv "NELISP_RUNTIME_PRODUCT_OUTPUT")
                   (error "Missing output directory")))
       (small (equal (getenv "NELISP_RUNTIME_CAPTURE_SMALL") "1"))
       (real-link (symbol-function 'nelisp-link-units-pe32))
       (run (lambda ()
              (catch 'runtime-capture
                (cl-letf (((symbol-function 'nelisp-link-units-pe32)
                           (lambda (_out units _entry imports opts)
                             (throw 'runtime-capture (list units imports opts)))))
                  (nelisp-standalone-build-reader)
                  (error "The reader build did not reach the PE linker")))))
       (captured
        (if small
            (cl-letf (((symbol-function 'nelisp-standalone--reader-units)
                       (lambda ()
                         (list (nelisp-link-unit-from-aot
                                "capture-probe.o"
                                (nelisp-aot-compile-to-link-unit
                                 '(defun _start () 42) :format 'elf)))))
                      ((symbol-function 'nelisp-standalone--with-stackmap-unit)
                       #'identity)
                      ((symbol-function 'nelisp-standalone--hot-layout)
                       #'identity))
              (funcall run))
          (funcall run)))
       (units (nth 0 captured))
       (imports (nth 1 captured))
       (options (nth 2 captured))
       (file (expand-file-name "runtime-capture.eld" output))
       (stock (expand-file-name "nelisp.exe" output)))
  (make-directory output t)
  (message "CAPTURED %d runtime units" (length units))
  (let ((coding-system-for-write 'no-conversion)
        (print-length nil) (print-level nil)
        (print-escape-nonascii t) (print-escape-control-characters t))
    (with-temp-file file
      (prin1 (cons units imports) (current-buffer))))
  (funcall real-link stock units "_start" imports options)
  (message "STOCK DIGEST %s" (nelisp-standalone--stamp-build-digest stock))
  (princ "RUNTIME-CAPTURE-PASS\n"))
