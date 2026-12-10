;;; nelisp-divergence-ledger-test.el --- Document GNU compatibility cases -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'ert)
;; PARITY-TOLERANCE GNU-NETWORK-PEER-METADATA
(ert-deftest nelisp-network-accepted-peer-metadata ()
  "Record the adapter's current output for GNU-NETWORK-PEER-METADATA."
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
  "Check the fixnum endpoints specified by Doc 254 for the selected profile."
  (let* ((profile (getenv "NELISP_TEST_NUMERIC_PROFILE"))
         (bounds (cdr (assoc profile '(("MCU-16" "-8192" "8191")
                                       ("MCU-32" "-536870912" "536870911"))))))
    (skip-unless bounds)
    (should (equal (number-to-string most-negative-fixnum) (nth 0 bounds)))
    (should (equal (number-to-string most-positive-fixnum) (nth 1 bounds)))
    (should (fixnump most-negative-fixnum))
    (should (fixnump most-positive-fixnum))))

(provide 'nelisp-divergence-ledger-test)
;;; nelisp-divergence-ledger-test.el ends here
