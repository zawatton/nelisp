;;; nelisp-cc-module-callback-test.el --- entry of dynamic modules -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; tools/emacs-module-smoke.sh runs real modules.  These tests need neither
;; the runtime nor a C compiler.

(require 'ert)
(require 'cl-lib)
(require 'nelisp-aot-compiler)
(require 'nelisp-cc-rootstack)
(require 'nelisp-cc-module-callback)
(require 'nelisp-native-load)
(let ((root (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))))
  (add-to-list 'load-path (expand-file-name "scripts" root))
  (add-to-list 'load-path (expand-file-name "packages/emacs-lib-core/src" root)))
(require 'nelisp-standalone-build)

(ert-deftest nelisp-cc-module-callback/compiles ()
  (let* ((unit (nelisp-aot-compile-to-link-unit
                (cons 'seq
                      (append (cdr nelisp-cc-rootstack--source)
                              '((defun wf_bytecode_w_cons2 (a b) 0)
                                (defun wf_write_int_w (a b) 0)
                                (defun wf_bytecode_root_exhausted () 0)
                                (defun wf_slow_named_w (args env a b c d n) 0)
                                (defun nl_word_canon (w) w)
                                (defun nl_val_tag (w) 0)
                                (defun nl_ct_head_slot (env) env))
                              nelisp-cc-module-callback--source))
                :arch 'x86_64 :format 'elf))
         (symbols (mapcar (lambda (item) (plist-get item :name))
                          (plist-get unit :symbols))))
    (dolist (name '("nelisp_module_callback_entry" "nl_module_function_p"
                    "nl_module_function_apply_w" "nl_module_callback_exit"))
      (should (member name symbols)))))

(ert-deftest nelisp-cc-module-callback/bridge-entry-is-paired ()
  (should (member "nelisp_module_callback_entry" nelisp-native-load-bridgeable-symbols))
  (should (equal nelisp-native-load-bridgeable-symbols
                 nelisp-standalone--reader-neln-bridgeable-symbols)))

(ert-deftest nelisp-cc-module-callback/lisp-names ()
  "The packed names in the native unit are the functions of the Lisp layer."
  (let ((names nil))
    (cl-labels ((walk (form)
                  (when (consp form)
                    (when (eq (car form) 'wf_slow_named_w)
                      (let ((words (cl-subseq form 3 7)) (length (nth 7 form)) (bytes nil))
                        (dolist (word words)
                          (dotimes (i 8) (push (logand (ash word (* -8 i)) 255) bytes)))
                        (push (apply #'string (cl-subseq (nreverse bytes) 0 length)) names)))
                    (while (consp form) (walk (pop form))))))
      (walk nelisp-cc-module-callback--source))
    (should (equal (sort names #'string<)
                   '("nelisp-module--callback" "nelisp-module--funcall"
                     "nelisp-module--note-exit")))
    (let ((source (with-temp-buffer
                    (insert-file-contents (locate-library "emacs-cc-emacs-module-1.el"))
                    (buffer-string))))
      (dolist (name names)
        (should (string-match-p (concat "(defun " (regexp-quote name) " ") source))))))

(ert-deftest nelisp-cc-module-callback/catch-all-node ()
  "`nl_ct_target_p' accepts a node whose tag word is its own address."
  (should (string-match-p
           (regexp-quote "(if (= (heap-read-u64 node 16) node) 1")
           (prin1-to-string nelisp-standalone--catch-throw-source))))

(provide 'nelisp-cc-module-callback-test)
;;; nelisp-cc-module-callback-test.el ends here
