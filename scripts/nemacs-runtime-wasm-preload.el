;;; nemacs-runtime-wasm-preload.el --- what a WebAssembly host lacks -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Loaded into the editor image of `make wasm-runtime-dump' only (Doc 192
;; section 9).  Each function below needs something the module's host does not
;; have; it signals an error that names it, instead of failing inside the
;; implementation with an unrelated message.  Processes signal by
;; themselves (`nelisp--check-processes').

(dolist (entry '((load-average . "load figures")
                 (make-thread . "threads")
                 (sqlite-open . "SQLite databases")
                 (native-compile . "native compilers")
                 (native-compile-async . "native compilers")
                 (batch-native-compile . "native compilers")
                 (native-elisp-load . "native code files")
                 (module-load . "native modules")
                 (make-network-process . "sockets")
                 (make-serial-process . "serial ports")))
  (let ((name (car entry))
        (missing (cdr entry)))
    (defalias name
      (lambda (&rest _)
        (signal 'error (list (format "%s: there are no %s in WebAssembly"
                                     name missing)))))))

;;; nemacs-runtime-wasm-preload.el ends here
