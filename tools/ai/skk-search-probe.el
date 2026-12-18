;;; skk-search-probe.el --- Matched warm SKK diagnostics -*- lexical-binding: t; -*-
;; Run after dump reinit, or GNU -Q, with SKK_PROBE_PACKAGE and SKK_PROBE_JISYO.
;; Generate SKK_PROBE_BINARY_JISYO with selfgate/gen-skc-binary-fixture.py.
;; HOME/TMPDIR and CPU/resource limits belong to the invoking runner.
(setq user-emacs-directory (expand-file-name ".emacs.d/" (getenv "HOME"))
      temporary-file-directory (file-name-as-directory (getenv "TMPDIR")))
(add-to-list 'load-path (getenv "SKK_PROBE_PACKAGE"))
(require 'skk)
(require 'skk-num)
(defvar skk-probe-file (cons (getenv "SKK_PROBE_JISYO") 'utf-8-unix))
(defvar skk-probe-counts (make-hash-table :test 'eq))
(defvar skk-probe-costs (make-hash-table :test 'eq))
(defun skk-probe-lookup (limit)
  (let ((skk-henkan-key "かな") (skk-henkan-okurigana nil) (skk-okuri-char nil))
    (skk-search-jisyo-file
     (if (= limit 0) skk-probe-file
       (cons (getenv "SKK_PROBE_BINARY_JISYO") 'utf-8-unix)) limit t)))
(dolist (limit '(0 10000))
  (unless (equal (skk-probe-lookup limit) '("仮名" "佳奈"))
    (error "Wrong warm result"))
  (garbage-collect)
  (let (times)
    (dotimes (_ 7)
      (let ((start (float-time)))
        (dotimes (_ 100) (skk-probe-lookup limit))
        (push (* 10000 (- (float-time) start)) times)))
    (setq times (sort times #'<))
    (princ (format "SKK-US limit=%d median=%.3f samples=%S\n"
                   limit (nth 3 times) times))))
;; Instrumented costs include clock/observer effects and nested work. These
;; are inclusive activation costs, not disjoint costs or normal wall timings.
(let (installed)
  (unwind-protect
      (progn
        (dolist (name '(get-buffer buffer-live-p goto-char beginning-of-line
                       search-forward looking-at buffer-substring-no-properties
                       char-after))
          (let ((fn name))
            (let ((observer
                   (lambda (original &rest args)
                     (let ((start (float-time)))
                       (prog1 (apply original args)
                         (puthash fn (1+ (gethash fn skk-probe-counts 0)) skk-probe-counts)
                         (puthash fn (+ (- (float-time) start)
                                        (gethash fn skk-probe-costs 0.0)) skk-probe-costs))))))
              (advice-add fn :around observer)
              (push (cons fn observer) installed))))
        (dolist (limit '(0 10000))
          (clrhash skk-probe-counts)
          (clrhash skk-probe-costs)
          (dotimes (_ 100) (skk-probe-lookup limit))
          (dolist (entry (reverse installed))
            (let* ((fn (car entry)) (count (gethash fn skk-probe-counts 0)))
              (princ (format "PRIMITIVE limit=%d name=%s calls/search=%.2f observed-us/call=%.3f\n"
                             limit fn (/ count 100.0)
                             (if (= count 0) 0.0
                               (/ (* 1000000 (gethash fn skk-probe-costs 0.0)) count))))))))
    (dolist (entry installed) (advice-remove (car entry) (cdr entry)))))
