;;; par-native-comp-async-large-load-path.el --- Worker arguments -*- lexical-binding: t; coding: utf-8-unix -*-

(require 'comp-run)

(let* ((root (make-temp-file "par-native-large-path-" t))
       (process-environment (copy-sequence process-environment))
       (user-emacs-directory (file-name-as-directory root))
       (source (expand-file-name "leaf.el" root))
       (cache (expand-file-name "cache" root))
       (native-comp-eln-load-path (list cache))
       (native-comp-async-report-warnings-errors 'silent)
       (local (fboundp 'nelisp--native-subr-create))
       (can-load (or (not local)
                     (and (executable-find "ld")
                          (condition-case nil
                              (progn (nl-ffi-call "dlerror") t)
                            (error nil)))))
       (load-path (append load-path
                          (let (paths)
                            (dotimes (i 2000)
                              (push (format "%s/%04d-%s-é/" root i (make-string 105 ?x))
                                    paths))
                            paths)))
       (done nil)
       (native-comp-async-all-done-hook (list (lambda () (setq done t)))))
  (unwind-protect
      (progn
        (setenv "HOME" root)
        (unless (> (let ((print-length nil) (print-level nil))
                     (length (prin1-to-string load-path)))
                   200000)
          (error "Fixture did not exceed 200 KB"))
        (when (and (equal (getenv "NELISP_TEST_REQUIRE_ELN") "1") (not can-load))
          (error "This test requires a working native loader and linker"))
        (with-temp-file source
          (insert ";;; -*- lexical-binding: t; -*-\n(defun par-large-path-leaf () 17)\n"))
        (let ((deadline (+ (float-time) 120)))
          (native-compile-async source)
          (while (and (not done) (< (float-time) deadline))
            (sleep-for 0.02)))
        (unless done (error "Long-path worker never finished"))
        (let ((output (comp-el-to-eln-filename source cache))
              (log (with-current-buffer comp-async-buffer-name (buffer-string))))
          (when (string-match-p "worker exited\\|Error:" log)
            (error "Long-path worker failed: %s" log))
          (if can-load
              (progn
                (unless (file-regular-p output)
                  (error "Long-path worker produced no ELN: %s" log))
                (when local
                  (native-elisp-load output)
                  (unless (and (native-comp-function-p
                                (symbol-function 'par-large-path-leaf))
                               (= (par-large-path-leaf) 17))
                    (error "Long-path worker artifact did not load"))))
            (unless (and (equal (gethash source comp-no-native-file-h)
                                "native compilation unavailable")
                         (not (file-exists-p output)))
              (error "Static worker failed to report its capability: %s" log))))
        (when (get-buffer-window "*Warnings*")
          (error "Successful worker displayed the warnings window"))
        (prin1 t)
        (terpri))
    (delete-directory root t)))
