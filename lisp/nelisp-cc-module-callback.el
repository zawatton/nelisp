;;; nelisp-cc-module-callback.el --- entry of the dynamic module environment -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; The only native part of the dynamic module support (GNU emacs-module.c).
;; Everything else is Lisp: packages/emacs-lib-core/src/
;; emacs-cc-emacs-module-1.el.
;;
;; Clause 2 of the native-surface rule (evaluator entry): a C function calls
;; back into Lisp, and no Lisp form can be the target of a C call.  No reader
;; builtin is added; Lisp obtains the address through the loader's symbol
;; bridge.
;;
;; Differences from nelisp-cc-eln-callback7.el, which serves one bounded .eln
;; probe: no activation table, so neither a depth limit nor a last-in-first-out
;; order between callbacks; no pinned slots; and every exit stops here, because
;; a C frame can't be unwound (GNU's MODULE_HANDLE_NONLOCAL_EXIT).

;;; Code:

(defconst nelisp-cc-module-callback--source
  '((defun nl_module_function_p (value)
      ;; A record whose type is the symbol `module-function' and whose
      ;; first slot is the module mark (`nelisp-module--mark'), so that
      ;; `record' with that type name alone makes no function, as in GNU.
      (if (if (vw-is immediate value) 1 (< value 4096)) 0
        (if (/= (nl_val_tag value) 12) 0
          (let* ((type (nl_record_type_word value)))
            (if (/= (nl_val_tag type) 4) 0
              (if (= (sexp-name-eq type "module-function") 0) 0
                (if (< (nl_record_length value) 1) 0
                  ;; The mark is an uninterned symbol (kind 16).
                  (if (= (nl_val_tag (nl_record_slot_word value 0)) 16) 1 0))))))))
    (defun nl_module_function_apply_w (function args env _pad)
      ;; (nelisp-module--funcall FUNCTION ARG...), GNU's funcall_module.
      (let* ((mark (nl_root_mark env)) (roots (nl_root_frame env 1)))
        (if (= roots 0) (seq (wf_bytecode_root_exhausted) 0)
          (seq
           (ptr-write-u64 roots 0 (wf_bytecode_w_cons2 (nl_word_canon function)
                                                       (nl_word_canon args)))
           (let* ((word (wf_slow_named_w (ptr-read-u64 roots 0) env
                                         7867067765078386030 7362590879455208559
                                         119212746174069 0 22)))
             (seq (nl_root_release env mark) word))))))
    (defun nl_module_callback_exit (frame env roots kind)
      ;; (nelisp-module--note-exit FRAME KIND TAG VALUE); KIND is 1 for a
      ;; signal and 2 for a throw, as in emacs_funcall_exit.
      (seq
       (ptr-write-u64 roots 0 (wf_bytecode_w_cons2 (nl_exit_val_w) (vw-nil)))
       (ptr-write-u64 roots 0 (wf_bytecode_w_cons2 (nl_exit_tag_w) (ptr-read-u64 roots 0)))
       (ptr-write-u64 roots 0 (wf_bytecode_w_cons2 (wf_write_int_w 0 kind) (ptr-read-u64 roots 0)))
       (ptr-write-u64 roots 0 (wf_bytecode_w_cons2 (wf_write_int_w 0 frame) (ptr-read-u64 roots 0)))
       (ptr-write-u64 268435472 0 0)
       (ptr-write-u64 (data-addr nl_bt_snapshot) 0 0)
       (if (= (wf_slow_named_w (ptr-read-u64 roots 0) env
                               7867067765078386030 7939051631758632047
                               8388368156902913135 0 24)
              0)
           (seq (ptr-write-u64 268435472 0 0)
                (ptr-write-u64 (data-addr nl_bt_snapshot) 0 0)
                1)
         0)))
    (defun nelisp_module_callback_entry (frame env)
      ;; Called by the environment stubs with the address of their register
      ;; save area.  Runs (nelisp-module--callback FRAME); answers through
      ;; FRAME.  Returns 0, or 1 when the exit could not be recorded.
      ;;
      ;; ROOTS+8..+31 is a catch node (see `nl_ct_active_prepare_w') whose
      ;; tag word is its own address: `nl_ct_target_p' accepts it for every
      ;; tag, like GNU's CATCHER_ALL.  The collector skips root addresses.
      (let* ((frame_v frame) (env_v env)
             (mark (nl_root_mark env_v))
             (roots (nl_root_frame env_v 4)))
        (if (= roots 0) 1
          (let* ((node (+ roots 8))
                 (head_slot (nl_ct_head_slot env_v))
                 (previous (heap-read-u64 head_slot 0))
                 (depth (heap-read-u64 env_v 96)))
            (seq
             (ptr-write-u64 node 0 1)
             (ptr-write-u64 node 8 previous)
             (ptr-write-u64 node 16 node)
             (ptr-write-u64 head_slot 0 node)
             (ptr-write-u64 roots 0 (wf_bytecode_w_cons2 (wf_write_int_w 0 frame_v) (vw-nil)))
             (let* ((word (wf_slow_named_w (ptr-read-u64 roots 0) env_v
                                           7867067765078386030 7146418097341424751
                                           30227092422290529 0 23))
                    (kind (heap-read-u64 268435472 0)))
               (seq
                (ptr-write-u64 head_slot 0 previous)
                (ptr-write-u64 env_v 96 depth)
                (let* ((status (if (/= word 0) 0
                                 (if (or (= kind 1) (= kind 2))
                                     (nl_module_callback_exit frame_v env_v roots kind)
                                   1))))
                  (seq (nl_root_release env_v mark) status))))))))))
  "AOT forms of the dynamic module callback, spliced into the applyfn unit.")

(provide 'nelisp-cc-module-callback)

;;; nelisp-cc-module-callback.el ends here
