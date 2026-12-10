;;; nelisp-divergence-ledger-test.el --- Pin intentional GNU differences -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)

(ert-deftest nelisp-network-accepted-peer-metadata ()
  "Pin the standalone adapter's accepted name and callback text."
  (skip-unless (fboundp 'nelisp-process-adapter--drain-and-fire-network))
  (let (listener client accepted log-message sentinel-message)
    (unwind-protect
        (progn
          (setq listener
                (make-network-process
                 :name "ledger-test" :server t :host "127.0.0.1" :service t
                 :log (lambda (_server child message)
                        (setq accepted child log-message message))
                 :sentinel (lambda (_child message)
                             (setq sentinel-message message))))
          (setq client
                (make-network-process
                 :name "ledger-client" :host "127.0.0.1"
                 :service (process-contact listener :service)))
          (let ((attempts 20))
            (while (and (not accepted) (> attempts 0))
              (accept-process-output nil 0.05)
              (setq attempts (1- attempts))))
          (should accepted)
          (should (string-match-p "\\`ledger-test <fd:[0-9]+>\\'" (aref accepted 1)))
          (should (equal log-message "accept\n"))
          (should (equal sentinel-message "open\n")))
      (when listener (delete-process listener))
      (when client (delete-process client))
      (when accepted (delete-process accepted)))))

(ert-deftest nelisp-mcu-integer-range ()
  "Pin the target bounds supplied by the selected Doc 253 profile build."
  (skip-unless (member (getenv "NELISP_TEST_NUMERIC_PROFILE") '("MCU-16" "MCU-32")))
  (should (equal (number-to-string most-negative-fixnum)
                 (getenv "NELISP_TEST_MCU_MIN_FIXNUM")))
  (should (equal (number-to-string most-positive-fixnum)
                 (getenv "NELISP_TEST_MCU_MAX_FIXNUM")))
  (should (fixnump most-negative-fixnum))
  (should (fixnump most-positive-fixnum)))

(provide 'nelisp-divergence-ledger-test)
;;; nelisp-divergence-ledger-test.el ends here
