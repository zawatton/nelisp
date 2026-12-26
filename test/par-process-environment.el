;;; par-process-environment.el --- Spawn environment parity -*- lexical-binding: t; -*-

(defun par-process-environment--run (program &rest arguments)
  (let ((output (generate-new-buffer " *par-process-environment*")))
    (unwind-protect
        (let ((status (apply #'process-file program nil output nil arguments)))
          (cons status (with-current-buffer output (buffer-string))))
      (kill-buffer output))))

(defun par-process-environment--matching-lines (prefixes)
  (let ((lines (split-string (cdr (par-process-environment--run "/usr/bin/env"))
                             "\n" t))
        (result nil))
    (while lines
      (let ((line (car lines)) (names prefixes))
        (while (and names (not (string-prefix-p (car names) line)))
          (setq names (cdr names)))
        (when names (push line result)))
      (setq lines (cdr lines)))
    (nreverse result)))

(let ((process-environment
       '("PAR_ENV_ORDER=first" "PAR_ENV_DUP=first" "PAR_ENV_DUP=second"
         "PAR_ENV_REMOVE" "PAR_ENV_REMOVE=late" "PAR_ENV_AFTER=visible"
         "PAR_ENV_NUL\0=value"
         "DISPLAY")))
  (prin1 (list 'let-environment
               (par-process-environment--matching-lines
                '("PAR_ENV_"))))
  (terpri))

(let ((process-environment
       (list (concat "X" (string 0) "a") "X=late" "DISPLAY")))
  (prin1 (list 'nul-name-tombstone
               (par-process-environment--matching-lines '("X="))))
  (terpri))

(with-temp-buffer
  (setq-local process-environment
              '("PAR_ENV_LOCAL=visible" "PAR_ENV_LOCAL_DUP=first"
                "PAR_ENV_LOCAL_DUP=second" "DISPLAY"))
  (prin1 (list 'buffer-local-environment
               (par-process-environment--matching-lines
                '("PAR_ENV_LOCAL"))))
  (terpri))

(let ((process-environment '("PAR_ENV_SET=before" "DISPLAY")))
  (let ((before (par-process-environment--matching-lines '("PAR_ENV_SET="))))
    (setenv "PAR_ENV_SET" "after")
    (prin1 (list 'setenv-between-spawns before
                 (par-process-environment--matching-lines '("PAR_ENV_SET="))))
    (terpri)))

(let* ((entry (copy-sequence "PAR_ENV_MUTABLE=one"))
       (process-environment (list entry "DISPLAY"))
       (before (par-process-environment--matching-lines '("PAR_ENV_MUTABLE="))))
  (aset entry (1- (length entry)) ?2)
  (prin1 (list 'same-cons-in-place-mutation before
               (par-process-environment--matching-lines '("PAR_ENV_MUTABLE="))))
  (terpri))

(let ((locale-coding-system 'iso-latin-1-unix)
      (process-environment '("DISPLAY")))
  (setenv "PAR_ENV_LATIN1" "é")
  (let ((encoded (par-process-environment--run
                  "/usr/bin/python3" "-c"
                  "import os; print(os.environb[b'PAR_ENV_LATIN1'].hex())")))
    (prin1 (list 'setenv-locale-bytes (car encoded)
                 (car (split-string (cdr encoded) "\n" t))))
    (terpri)))

(let ((locale-coding-system 'iso-latin-1-unix)
      (process-environment '("PAR_ENV_RAW=é" "DISPLAY")))
  (let ((encoded (par-process-environment--run
                  "/usr/bin/python3" "-c"
                  "import os; print(os.environb[b'PAR_ENV_RAW'].hex())")))
    (prin1 (list 'manual-multibyte-raw-bytes
                 (car encoded) (car (split-string (cdr encoded) "\n" t))))
    (terpri)))

(let ((process-environment
       (list (concat "PAR_ENV_BYTE8="
                     (string-as-multibyte (unibyte-string 255)))
             "DISPLAY")))
  (let ((encoded (par-process-environment--run
                  "/usr/bin/python3" "-c"
                  "import os; print(os.environb[b'PAR_ENV_BYTE8'].hex())")))
    (prin1 (list 'byte8-raw-bytes
                 (car encoded) (car (split-string (cdr encoded) "\n" t))))
    (terpri)))

(let ((initial-environment '("DISPLAY=:parity-initial"))
      (process-environment '("PAR_ENV_INITIAL=present")))
  (prin1 (list 'initial-display-fallback
               (par-process-environment--matching-lines '("DISPLAY="))))
  (terpri))

(let ((initial-environment '("DISPLAY=:parity-initial"))
      (process-environment
       (list (concat "DISPLAY" (string 0) "a") "PAR_ENV_NUL_DISPLAY=present")))
  (prin1 (list 'nul-display-tombstone
               (par-process-environment--matching-lines '("DISPLAY="))))
  (terpri))

(let ((process-environment '("PWD=/stale/pwd" "DISPLAY")))
  (let ((result (par-process-environment--run
                 "/usr/bin/python3" "-c"
                 "import os; print(os.environb[b'PWD'] == os.getcwdb())")))
    (prin1 (list 'pwd-correction
                 (car result) (car (split-string (cdr result) "\n" t))))
    (terpri)))

;; The DISPLAY a child gets follows `initial-environment' as it changes, and
;; arguments reach it as the same bytes.
(let ((process-environment (list "PATH=/usr/bin:/bin"))
      (initial-environment (list "DISPLAY=:7")))
  (dotimes (_ 2)
    (prin1 (shell-command-to-string "printf %s \"$DISPLAY\""))
    (terpri))
  (aset (car initial-environment) 9 ?8)
  (prin1 (shell-command-to-string "printf %s \"$DISPLAY\""))
  (terpri)
  (prin1 (with-temp-buffer
           (call-process "printf" nil t nil "%s|" "abc" (unibyte-string 200 65) "é")
           (append (buffer-string) nil)))
  (terpri))
