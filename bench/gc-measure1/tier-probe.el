;;; tier-probe.el --- Snapshot cumulative allocation counters -*- lexical-binding: t; -*-

(defun g0-tier-read (name offset)
  (let* ((address (string-to-number (getenv name)))
         (word (ptr-read-u64 address offset)))
    (if (>= word (ash 1 63)) (- word (ash 1 64)) word)))

(defun g0-tier-counters ()
  (if (fboundp 'ptr-read-u64)
      (list :physical
            (+ (g0-tier-read "G0_STATS" 0) (g0-tier-read "G0_STATS" 32)
               (- (g0-tier-read "G0_UNTIL_BASE" 0) (g0-tier-read "G0_UNTIL" 0)))
            :conses (g0-tier-read "G0_TYPED" 88)
            :symbols (g0-tier-read "G0_TYPED" 440)
            :floats (g0-tier-read "G0_FLOAT" 48)
            :string-bytes (g0-tier-read "G0_STRINGS" 88)
            :vector-bytes (g0-tier-read "G0_POLICY" 40)
            :last-live (g0-tier-read "G0_STATS" 16)
            :limit (g0-tier-read "G0_STATS" 8))
    (memory-use-counts)))

(defvar g0-tier-before nil)
(defvar g0-tier-gc-before nil)
(defvar g0-tier-count-before nil)

(defun g0-tier-begin ()
  (setq gc-cons-threshold (string-to-number (or (getenv "G0_THRESHOLD") "800000"))
        gc-cons-percentage (string-to-number (or (getenv "G0_PERCENTAGE") "1.0")))
  (setq g0-tier-count-before gcs-done
        g0-tier-gc-before gc-elapsed
        g0-tier-before (g0-tier-counters)))

(defun g0-tier-end ()
  (let ((after (g0-tier-counters)))
    (unless (= g0-tier-i g0-tier-n) (error "Incomplete tier workload"))
    (princ (format "G0-TIER iterations=%d collections=%d gc=%.9f before=%S after=%S\n"
                   g0-tier-n (- gcs-done g0-tier-count-before)
                   (- gc-elapsed g0-tier-gc-before) g0-tier-before after))))
