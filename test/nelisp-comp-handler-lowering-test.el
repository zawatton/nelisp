;;; nelisp-comp-handler-lowering-test.el --- Test handler liveness -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
(require 'nelisp-comp-handler-lowering)

(ert-deftest nelisp-comp-handler-lowering-handler-edge-stack-map ()
  (let* ((tag (make--comp-mvar :slot 0))
         (overwritten (make--comp-mvar :slot 1))
         (result (make--comp-mvar :slot 2))
         (argument (make--comp-mvar :slot 3))
         (push (list 'push-handler 'condition-case tag 'landing 'guarded))
         (call (list 'set result (list 'call 'identity argument)))
         (blocks (make-hash-table :test 'eq)))
    (puthash 'entry (make-comp-block-cstr :insns (list push)) blocks)
    (puthash 'guarded (make-comp-block-cstr :insns
                                      (list (list 'setimm overwritten nil)
                                            call '(jump done)))
             blocks)
    (puthash 'landing (make-comp-block-cstr :insns
                                      (list (list 'fetch-handler result)
                                            (list 'call 'consume overwritten)
                                            '(jump done)))
             blocks)
    (puthash 'done (make-comp-block-cstr :insns (list (list 'return result))) blocks)
    (pcase-let ((`(,safepoints . ,continuations)
                 (nelisp-comp-handler-lowering-stack-maps blocks #'comp-mvar-slot)))
      (should (equal (sort (append (gethash push safepoints) nil) #'<) '(0 1 3)))
      (should (equal (gethash push continuations) [1]))
      (should (equal (gethash call safepoints) [3])))))

(provide 'nelisp-comp-handler-lowering-test)
;;; nelisp-comp-handler-lowering-test.el ends here
