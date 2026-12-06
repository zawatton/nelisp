;;; regexp-cache-ir.el --- Instruction counts across regexp cache contexts -*- lexical-binding: t; -*-

;; Run each KIND (native or portable) with the same ROUNDS and subtract the
;; CONTROL run. The optional START and STOP callbacks bracket the workload.
;; PROVE reports NeLisp compile counts outside Ir runs. Use the symbol
;; 'assert for the gate, which requires zero compiles after warm-up.
;; GNU 31.1 keeps 20 compiled regexps, so a 50-pattern cycle also tests
;; compilation there.
(defvar journal-regexp-cache-native-compiles 0)
(defun journal-regexp-cache-count-compile (&rest _)
  (setq journal-regexp-cache-native-compiles (1+ journal-regexp-cache-native-compiles)))

(defun journal-regexp-cache-buffer (mode portable)
  (let ((buffer (generate-new-buffer " *regexp cache*")))
    (with-current-buffer buffer
      (funcall mode)
      (set-syntax-table (copy-syntax-table))
      (when (and portable (eq mode 'text-mode))
        (let ((table (copy-case-table (current-case-table))))
          (set-case-syntax-pair ?X ?z table)
          (set-case-table table))))
    buffer))

(defun journal-regexp-cache-loop (buffers cases edits rounds search)
  (let ((matches 0))
    (dotimes (round rounds)
      (when edits
        (modify-syntax-entry ?~ (if (zerop (% round 2)) "_" ".") edits))
      (with-current-buffer (nth (% round 3) buffers)
        (let ((case-fold-search (zerop (% round 2))))
          (dolist (pair cases)
            (when (funcall search (car pair) (cdr pair))
              (setq matches (1+ matches)))))))
    matches))

(defun journal-regexp-cache-run (kind rounds &optional control prove start stop)
  "Run ROUNDS of 50 regexps for KIND, or the matched CONTROL loop."
  (let* ((portable (eq kind 'portable))
         (search-spaces-regexp (and portable " +"))
         (buffers (mapcar (lambda (mode) (journal-regexp-cache-buffer mode portable))
                          '(fundamental-mode text-mode prog-mode)))
         (edits (copy-syntax-table))
         (cases nil))
    (unwind-protect
        (progn
          (dotimes (i 50)
            (push (cons (format "\\`[[:space:]]\\w+%02d\\'" i)
                        (format " abc%02d" i))
                  cases))
          ;; Warm each combination of table and case-fold setting.
          (journal-regexp-cache-loop buffers cases nil 6 #'string-match)
          (let ((native (and prove (fboundp 'nlre--nat-compile)))
                (misses (and (boundp 'nlre--compiled-cache-misses)
                             nlre--compiled-cache-misses))
                (journal-regexp-cache-native-compiles 0)
                matches elapsed)
            (when native (advice-add 'nlre--nat-compile :before #'journal-regexp-cache-count-compile))
            (unwind-protect
                (let ((time (float-time)))
                  (when start (funcall start))
                  (setq matches
                        (journal-regexp-cache-loop buffers cases edits rounds
                                                   (if control #'ignore #'string-match)))
                  (when stop (funcall stop))
                  (setq elapsed (- (float-time) time)))
              (when native (advice-remove 'nlre--nat-compile #'journal-regexp-cache-count-compile)))
            (unless (= matches (if control 0 (* rounds 50)))
              (error "Unexpected match count: %s" matches))
            (let ((portable-compiles (and misses (- nlre--compiled-cache-misses misses)))
                  (native-compiles (and native journal-regexp-cache-native-compiles)))
              (prin1 (list kind matches elapsed portable-compiles native-compiles))
              (terpri)
              (when (and (eq prove 'assert)
                         (or (and portable-compiles (> portable-compiles 0))
                             (and native-compiles (> native-compiles 0))))
                (error "Warm regexp cache recompiled in the %s row" kind)))))
      (mapc #'kill-buffer buffers))))
