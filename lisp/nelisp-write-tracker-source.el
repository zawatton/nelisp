;;; nelisp-write-tracker-source.el --- Raw signal handler source -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun nelisp-write-tracker-handler-source ()
  "Return the closed NeLisp handler body; STATE is the stub's fourth argument.
Offsets are documented in docs/design/255-native-signal-handlers.md."
  '(let* ((tid (syscall-direct 186 0 0 0 0 0 0))
          (action 0) (addr 0) (page 0) (index 0) (word 0) (bit 0) (rc 0))
     (seq
      (ptr-write-u64 state 88 (+ (ptr-read-u64 state 88) 1))
      (if (= tid (ptr-read-u64 state 0))
          (if (= (ptr-read-u64 state 8) 0)
              (seq
               (ptr-write-u64 state 8 1)
               ;; A diagnostic address, zero in production; used to prove
               ;; actual recursive SIGSEGV delivery, not just test the flag.
               (if (= (ptr-read-u64 state 72) 0) 0
                 (ptr-write-u64 (ptr-read-u64 state 72) 0 1))
               (setq addr (ptr-read-u64 info 16))
               (if (= signo 11)
                   (if (= (ptr-read-u32 info 8) 2)
                       (if (>= addr (ptr-read-u64 state 16))
                           (if (< addr (ptr-read-u64 state 24))
                               (if (= (logand (ptr-read-u64 context 192) 18) 2)
                                   (seq
                                    (setq page (logand addr -4096))
                                    (setq index (sar (- page (ptr-read-u64 state 16)) 12))
                                    (setq word (+ (ptr-read-u64 state 32) (* (sar index 6) 8)))
                                    (setq bit (shl 1 (logand index 63)))
                                    (ptr-write-u64 word 0 (logior (ptr-read-u64 word 0) bit))
                                    ;; Offset 104 injects ENOMEM for deterministic failure tests.
                                    (setq rc (if (= (ptr-read-u64 state 104) 0)
                                                 (syscall-direct 10 page 4096 3 0 0 0) -12))
                                    (if (= rc 0) (setq action 0)
                                      (if (= rc -12)
                                          (seq
                                           ;; Logical all-dirty flag avoids a handler-time
                                           ;; loop and includes all bitmap padding safely.
                                           (ptr-write-u64 state 112 1)
                                           (ptr-write-u64 state 56 0)
                                           (if (= (syscall-direct 10 (ptr-read-u64 state 16)
                                                                   (- (ptr-read-u64 state 24)
                                                                      (ptr-read-u64 state 16)) 3 0 0 0) 0)
                                               (setq action 0)
                                             (setq action (ptr-read-u64 state 48))))
                                        (setq action (ptr-read-u64 state 48)))))
                                 (setq action (ptr-read-u64 state 40)))
                             (setq action (ptr-read-u64 state 40)))
                         (setq action (ptr-read-u64 state 40)))
                     (setq action (ptr-read-u64 state 40)))
                 (setq action (ptr-read-u64 state 40))))
            (setq action (ptr-read-u64 state 48)))
        (setq action (ptr-read-u64 state 48)))
      (if (= action 0)
          (seq (ptr-write-u64 state 8 0) 0)
        (seq
         ;; Disarm must release every protected page even when chaining
         ;; to a custom disposition that returns to the interrupted writer.
         (syscall-direct 10 (ptr-read-u64 state 16)
                         (- (ptr-read-u64 state 24) (ptr-read-u64 state 16)) 3 0 0 0)
         (ptr-write-u64 state 56 0)
         (if (= (ptr-read-u64 action 0) 1)
             (setq action (ptr-read-u64 state 48)) 0)
         (if (< (syscall-direct 13 11 action 0 8 0 0) 0)
             (seq
              (setq action (ptr-read-u64 state 48))
              (if (< (syscall-direct 13 11 action 0 8 0 0) 0)
                  (syscall-direct 231 139 0 0 0 0 0) 0)) 0)
         (if (< (syscall-direct 14 1 (ptr-read-u64 state 80) 0 8 0 0) 0)
             (syscall-direct 231 139 0 0 0 0 0) 0)
         (if (< (syscall-direct 234 (syscall-direct 39 0 0 0 0 0 0) tid 11 0 0 0) 0)
             (syscall-direct 231 139 0 0 0 0 0) 0)
         ;; A previous custom action can return. Default delivery cannot.
         (if (= (ptr-read-u64 action 0) 0)
             (syscall-direct 231 139 0 0 0 0 0) 0))))))

(provide 'nelisp-write-tracker-source)
;;; nelisp-write-tracker-source.el ends here
