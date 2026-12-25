;;; ir-bcm-row.el --- Compiled bytecode mode line workload -*- lexical-binding: t; -*-

(let ((fixture (or (getenv "SELFGATE_BCM_ELC")
                   (expand-file-name
                    "../../../bench/census/bytecode-mode-line-fixture.elc"
                    (file-name-directory load-file-name)))))
  (unless (file-readable-p fixture)
    (error "Missing precompiled bcm fixture: %s" fixture))
  (load-file fixture))

(defvar bcm-fixture-last-result nil)

(defun selfgate-bcm (n)
  "Run N bcm rounds after identical buffer setup and warmup."
  (let ((left (generate-new-buffer " *bcm-left*"))
        (right (generate-new-buffer " *bcm-right*")))
    (unwind-protect
        (progn
          (with-current-buffer left (setq-local bcm-fixture-local-prefix "left"))
          (with-current-buffer right (setq-local bcm-fixture-local-prefix "right"))
          (let* ((actual (bcm-fixture-driver n (list left right)))
                 (expected (assq n bcm-fixture-expected)))
            (setq bcm-fixture-last-result actual)
            (unless (if expected
                        (= actual (cdr expected))
                      (if (= n 0) (= actual 0) (> actual 0)))
              (error "bcm checksum mismatch for %d rounds: %d" n actual))))
      (kill-buffer left)
      (kill-buffer right)))
  (princ "IR-ROW-COMPLETE\n"))
