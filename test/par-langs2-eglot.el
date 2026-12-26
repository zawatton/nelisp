;;; par-langs2-eglot.el --- eglot against a fake server on a pipe -*- lexical-binding: t; -*-
(load (expand-file-name "par-langs2-common" (file-name-directory load-file-name)) nil t)

(require 'eglot)
(require 'flymake)

(defun pl2-wait (pred)
  (let ((end (+ (float-time) 20)))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.05))
    (funcall pred)))

(defun pl2-diags ()
  (mapcar (lambda (d)
            (list (flymake-diagnostic-type d)
                  (pl2-pos (flymake-diagnostic-beg d))
                  (pl2-pos (flymake-diagnostic-end d))
                  (substring-no-properties (flymake-diagnostic-text d))))
          (flymake-diagnostics)))

(defun pl2-text ()
  (buffer-substring-no-properties (point-min) (point-max)))

(let* ((dir (make-temp-file "pl2eg" t))
       (file (expand-file-name "s.py" dir))
       (eglot-server-programs
        `((python-mode . ("python3" ,(expand-file-name "fake-lsp.py" pl2-dir)))))
       (eglot-sync-connect 20)
       (eglot-connect-timeout 20)
       (eglot-send-changes-idle-time 0.1)
       (eglot-autoshutdown nil))
  (unwind-protect
      (let ((inhibit-message t))
        (with-temp-file file
          (insert "def first():\nreturn bogus\n\nfirst()\nalph\n"))
        (find-file file)
        (pl2-try "eglot"
          (apply #'eglot--connect (eglot--guess-contact))
          (let ((server (eglot-current-server)))
            (pl2-say "server %S" (and server t))
            (pl2-say "info %S" (eglot--server-info server))
            (pl2-say "managed %S %S" eglot--managed-mode
                     (seq-filter (lambda (f) (string-prefix-p "eglot" (symbol-name f)))
                                 (seq-filter #'symbolp completion-at-point-functions))))
          (flymake-start)
          (pl2-wait #'flymake-diagnostics)
          (pl2-say "diags %S" (pl2-diags))
          (goto-char (point-min))
          (forward-line 3)
          (pl2-try "hover"
            (let (doc)
              (eglot-hover-eldoc-function
               (lambda (d &rest _) (setq doc (substring-no-properties d))))
              (pl2-wait (lambda () doc))
              (pl2-say "hover %S" doc)))
          (pl2-try "definition"
            (require 'xref)
            (let ((defs (xref-backend-definitions 'eglot "first")))
              (pl2-say "defs %S"
                       (mapcar (lambda (x)
                                 (list (substring-no-properties (xref-item-summary x))
                                       (xref-location-line (xref-item-location x))))
                               defs))))
          (pl2-try "imenu"
            (pl2-say "imenu %S" (mapcar #'substring-no-properties
                                        (mapcar #'car (eglot-imenu)))))
          (pl2-try "complete"
            (goto-char (point-min))
            (search-forward "\nalph")
            (let ((data (run-hook-with-args-until-success 'completion-at-point-functions)))
              (pl2-say "capf %S %S %S" (nth 0 data) (nth 1 data)
                       (sort (mapcar #'substring-no-properties (all-completions "alph" (nth 2 data))) #'string<)))
            (let ((tab-always-indent 'complete))
              (completion-at-point))
            (pl2-say "after %S" (pl2-text)))
          (pl2-try "format"
            (eglot-format-buffer)
            (pl2-say "formatted %S" (pl2-text)))
          (pl2-try "rename"
            (goto-char (point-min))
            (search-forward "def fi")
            (let ((eglot-confirm-server-edits nil)
                  (eglot-confirm-server-initiated-edits nil))
              (eglot-rename "second"))
            (pl2-say "renamed %S" (pl2-text)))
          (pl2-try "change"
            (goto-char (point-max))
            (insert "bogus()\n")
            (eglot--signal-textDocument/didChange)
            (pl2-wait (lambda () (= (length (flymake-diagnostics)) 2)))
            (pl2-say "diags %S" (pl2-diags)))
          (pl2-try "seen"
            (pl2-say "seen %S"
                     (jsonrpc-request (eglot-current-server) :test/seen nil)))
          (pl2-try "shutdown"
            (eglot-shutdown (eglot-current-server))
            (pl2-say "server %S managed %S" (eglot-current-server) eglot--managed-mode)))
        (set-buffer-modified-p nil)
        (kill-buffer))
    (delete-directory dir t)))
