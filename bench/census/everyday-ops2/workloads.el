;;; workloads.el --- Daily-command census fixtures -*- lexical-binding: t; -*-

(require 'cl-lib)

(defvar eo2-times nil)
(defvar eo2-details nil)
(defvar eo2-profile nil)
(defvar eo2-probe-active nil)
(defvar eo2-probes nil)
(defvar eo2-directory (file-name-as-directory (getenv "EO2_FIXTURES")))
(defvar eo2-child-command (list (getenv "EO2_PYTHON") (getenv "EO2_CHILD")))
(defvar eo2-ime-event)
(defconst eo2-marker "eo2-tail-marker-57")

(defun eo2-ms (start)
  (* 1000.0 (float-time (time-subtract (current-time) start))))

(defmacro eo2-time (name &rest forms)
  (declare (indent 1))
  `(let ((start (current-time))
         (eo2-probe-active t))
     (prog1 (progn ,@forms)
       (push (cons ,name (eo2-ms start)) eo2-times))))

(defun eo2-check (test context)
  (unless test (error "Census check failed: %S" context)))

(defun eo2-file (name)
  (expand-file-name name eo2-directory))

(defun eo2-probe-spec (case)
  (pcase case
    ((or "large" "long")
     '(find-file-noselect-1 after-find-file insert-file-contents
       files--insert-file-contents-1 files--read-file-text files--decode-file-bytes
       normal-mode hack-local-variables vc-find-file-hook file-writable-p
       so-long-detect-long-line-p search-backward end-of-line
       line-end-position emacs-line--eol-pos))
    ("autosave"
     '(do-auto-save emacs-cc-fileio-1--auto-save-buffer make-auto-save-file-name
       write-region files--write-region-1))
    ((or "backup-rename" "backup-copy")
     '(save-buffer basic-save-buffer backup-buffer backup-buffer-copy
       copy-file rename-file write-region basic-save-buffer-2))
    ("filter"
     '(accept-process-output emacs-process-accept-process-output
       nelisp-accept-process-output nelisp-process-accept-output
       emacs-process-dispatch-pending emacs-process-wait-fds
       emacs-process--native-drain-output nelisp-process-read-output
       eo2-process-filter insert))
    ((or "rpc" "rpc-ascii")
     '(jsonrpc-request jsonrpc-connection-send jsonrpc--process-filter
       jsonrpc--json-read jsonrpc--json-encode process-send-string
       accept-process-output emacs-process-wait-fds
       emacs-process--native-drain-output jsonrpc-connection-receive))
    ("ime"
     '(eo2-ime-key quail-input-method quail-start-conversion quail-start-translation
       quail-lookup-key quail-update-translation read-key-sequence
       emacs-command-loop-read-key-sequence self-insert-command
       font-lock-ensure font-lock-fontify-region jit-lock-fontify-now))
    ("skk"
     '(skk-insert skk-insert-str skk-kana-input font-lock-ensure
       font-lock-fontify-region jit-lock-fontify-now))
    ("vc"
     '(vc-git-command vc-git-after-dir-status-stage vc-git-dir-status-goto-stage
       make-process start-file-process process-file accept-process-output
       emacs-process-wait-fds))
    ((or "recover" "recover-same-window")
     '(recover-file insert-directory-safely insert-directory call-process
       find-file-noselect after-find-file insert-file-contents
       files--read-file-text files--decode-file-bytes))))

(defun eo2-install-probes (case)
  (when eo2-profile
    (dolist (function (eo2-probe-spec case))
      (when (fboundp function)
        (let* ((record (vector function 0 0.0 (symbol-file function 'defun)
                               (byte-code-function-p (symbol-function function))))
               (wrapper
                (lambda (original &rest args)
                  (if (not eo2-probe-active)
                      (apply original args)
                    (let ((start (current-time)))
                      (unwind-protect (apply original args)
                        (aset record 1 (1+ (aref record 1)))
                        (aset record 2 (+ (aref record 2) (eo2-ms start)))))))))
          (advice-add function :around wrapper)
          (push (cons record wrapper) eo2-probes))))))

(defun eo2-large (case)
  (let ((long (equal case "long"))
        (large-file-warning-threshold nil)
        buffer found)
    (eo2-install-probes case)
    (eo2-time "open" (setq buffer (find-file-noselect
                                  (eo2-file (if long "long.txt" "large.txt")))))
    (with-current-buffer buffer
      (if long
          (progn
            (goto-char (point-min))
            (eo2-time "end-of-line" (end-of-line))
            (eo2-check (= (point) (1+ (* 2 1024 1024))) (point)))
        (eo2-time "goto-max" (goto-char (point-max)))
        (eo2-time "search" (setq found (search-backward eo2-marker)))
        (eo2-check (= (- (point-max) found) (+ (* 128 1024) (length eo2-marker)))
                   (list found (point-max))))
      (list major-mode (buffer-size) (point) found))))

(defun eo2-autosave ()
  (let ((auto-save-list-file-prefix nil)
        (auto-save-list-file-name nil)
        (auto-save-file-name-transforms nil)
        buffers)
    (dotimes (index 20)
      (let ((buffer (find-file-noselect (eo2-file (format "auto-%02d.txt" index)))))
        (push buffer buffers)
        (with-current-buffer buffer
          (auto-save-mode 1)
          (goto-char (point-max))
          (insert "unsaved edit 日本語\n"))))
    (eo2-install-probes "autosave")
    (eo2-time "auto-save" (do-auto-save t))
    (let ((saved 0))
      (dolist (buffer buffers)
        (with-current-buffer buffer
          (eo2-check (and (buffer-modified-p) (file-exists-p buffer-auto-save-file-name))
                     buffer-auto-save-file-name)
          (setq saved (1+ saved))))
      (list saved))))

(defun eo2-backup (case)
  (let* ((make-backup-files t)
         (backup-by-copying (equal case "backup-copy"))
         (backup-enable-predicate (lambda (_) t))
         (file (eo2-file "backup.txt"))
         (buffer (find-file-noselect file)))
    (with-current-buffer buffer
      (goto-char (point-max))
      (insert "saved edit 日本語\n")
      (eo2-install-probes case)
      (eo2-time "save" (save-buffer))
      (eo2-check (and (not (buffer-modified-p))
                      (file-exists-p (concat file "~"))) "first save with backup")
      (list (buffer-size) (not (buffer-modified-p))))))

(defvar eo2-filter-last nil)
(defvar eo2-filter-max 0.0)
(defvar eo2-filter-calls 0)
(defvar eo2-filter-finish nil)
(defconst eo2-stream-size (* 50 1024 1024))

(defun eo2-process-filter (process output)
  (let ((now (current-time)))
    (when eo2-filter-last
      (setq eo2-filter-max
            (max eo2-filter-max (* 1000.0 (float-time
                                         (time-subtract now eo2-filter-last))))))
    (setq eo2-filter-last now
          eo2-filter-calls (1+ eo2-filter-calls)))
  (with-current-buffer (process-buffer process)
    (goto-char (point-max))
    (insert output)
    (when (= (buffer-size) eo2-stream-size)
      (setq eo2-filter-finish (current-time)))))

(defun eo2-filter ()
  (let ((eo2-filter-calls 0) (eo2-filter-max 0.0) (eo2-filter-last nil)
        (eo2-filter-finish nil)
        (gc-start (and eo2-profile (boundp 'gcs-done) gcs-done)))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (buffer-disable-undo)
      (eo2-install-probes "filter")
      (let ((start (current-time))
            (process (make-process :name "eo2-stream" :buffer (current-buffer)
                                   :command (append eo2-child-command '("stream"))
                                   :connection-type 'pipe :coding 'binary
                                   :sentinel #'ignore :filter #'eo2-process-filter
                                   :noquery t)))
        (unwind-protect
            (progn
              (let ((eo2-probe-active t))
                (while (and (not eo2-filter-finish)
                            (or (process-live-p process) (accept-process-output process 0.01)))
                  (accept-process-output process 0.1)))
              (while (process-live-p process)
                (accept-process-output process 0.1))
              (eo2-check eo2-filter-finish "last filter callback")
              (push (cons "stream" (* 1000.0 (float-time
                                             (time-subtract eo2-filter-finish start))))
                    eo2-times)
              (eo2-check (and (= (process-exit-status process) 0)
                              (= (buffer-size) eo2-stream-size))
                         (list (process-status process) (buffer-size)))
              (push (cons "max-gap-ms" eo2-filter-max) eo2-details)
              (push (cons "filter-calls" eo2-filter-calls) eo2-details)
              (when gc-start (push (cons "collections" (- gcs-done gc-start)) eo2-details))
              (list (buffer-size) (secure-hash 'sha256 (current-buffer))))
          (delete-process process))))))

(defun eo2-rpc (case)
  (require 'jsonrpc)
  (let ((connection
         (make-instance
          'jsonrpc-process-connection :name "eo2-rpc"
          :process
          (lambda ()
            (make-process :name "eo2-rpc"
                          :command (append eo2-child-command '("rpc"))
                          :connection-type 'pipe :stderr "*eo2-rpc stderr*"
                          :noquery t))))
        (uri (if (equal case "rpc-ascii") "file:///eo2/hover.txt" "file:///eo2/日本語.txt"))
        (positions nil))
    (unwind-protect
        (progn
          (eo2-install-probes case)
          (eo2-time "requests"
            (dotimes (index 200)
              (let ((result (jsonrpc-request
                             connection 'textDocument/hover
                             (list :textDocument (list :uri uri)
                                   :position (list :line index :character 7))
                             :timeout 5)))
                (push result positions))))
          (setq positions (nreverse positions))
          (eo2-check (= (length positions) 200) "RPC reply count")
          (cl-loop for reply in positions
                   for index from 0 do
                   (eo2-check (and (= (plist-get (plist-get reply :position) :line) index)
                                   (= (plist-get (plist-get reply :position) :character) 7)
                                   (equal (plist-get (plist-get reply :textDocument) :uri)
                                          uri)) reply))
          (list (length positions) 199 7 uri))
      (when eo2-profile
        (let* ((process (jsonrpc--process connection))
               (mark (process-mark process)))
          (with-current-buffer (process-buffer process)
            (princ "EO2 RPC receive state ")
            (prin1 (list :buffer-size (buffer-size)
                         :point (point)
                         :marker (marker-position mark)
                         :bytes-available (- (position-bytes mark) (position-bytes (point)))
                         :bytes-expected (jsonrpc--expected-bytes connection)
                         :multibyte enable-multibyte-characters))
            (terpri))))
      (jsonrpc-shutdown connection))))

(defun eo2-ime-key ()
  "Submit a roman key to the active input method and insert its output."
  (interactive)
  ;; The conversion map reads RET to commit the kana synchronously.
  (let ((unread-command-events (list 13))
        (input-method-use-echo-area nil))
    (dolist (event (funcall input-method-function eo2-ime-event))
      (let ((last-command-event event))
        (command-execute 'self-insert-command)))))

(defun eo2-ime (case)
  (require 'org)
  (let* ((skk (equal case "skk"))
         (buffer (generate-new-buffer "*eo2-org*"))
         (samples nil)
         (expected (make-string 500 ?あ)))
    (if skk
        (progn
          (push (getenv "EO2_SKK_PATH") load-path)
          (require 'skk)
          (require 'skk-cus))
      (require 'quail))
    (unwind-protect
        (progn
          (switch-to-buffer buffer)
          (org-mode)
          (insert "* Heading\nThis is a /sample/ line with 日本語.\n\n")
          (let ((noninteractive nil)) (font-lock-mode 1))
          ;; Batch mode has no redisplay. Fontify the dirty line explicitly.
          (font-lock-ensure)
          (if skk
              (skk-mode 1)
            (unless (assoc "japanese" input-method-alist)
              (load "leim-list" nil t))
            (activate-input-method "japanese")
            (eo2-check (eq input-method-function 'quail-input-method)
                       input-method-function))
          (let ((start-of-typing (point))
                (eo2-ime-event ?a)
                (command (if skk (key-binding "a") 'eo2-ime-key)))
            (when skk (eo2-check (eq command 'skk-insert) command))
            (eo2-install-probes case)
            (let ((eo2-probe-active t))
              (dotimes (_ 500)
                (let ((start (current-time))
                      (last-command-event ?a))
                  (command-execute command)
                  (font-lock-ensure start-of-typing (point))
                  (push (eo2-ms start) samples))))
            (eo2-check (equal expected (buffer-substring-no-properties start-of-typing (point)))
                       (list "translated text" (buffer-size) (point)))
            (eo2-check font-lock-mode "font-lock-mode")
            (princ "EO2 SAMPLES ")
            (mapc (lambda (x) (princ (format "%.6f " x))) (nreverse samples))
            (terpri)
            (list major-mode (if skk "skk" current-input-method) 500 "あ")))
      (kill-buffer buffer))))

(defun eo2-vc ()
  (require 'vc-dispatcher)
  (require 'vc-git)
  (let ((default-directory (file-name-as-directory (eo2-file "git")))
        (deadline (time-add (current-time) 40))
        finish rows)
    (with-temp-buffer
      (setq default-directory (file-name-as-directory (eo2-file "git")))
      (eo2-install-probes "vc")
      (let ((start (current-time))
            (eo2-probe-active t))
        (vc-git-dir-status-files
         default-directory nil
         (lambda (batch more)
           (setq rows (append batch rows))
           (unless more (setq finish (current-time)))))
        (while (and (not finish) (time-less-p (current-time) deadline))
          (accept-process-output nil 0.1))
        (eo2-check finish "git status callback")
        (push (cons "status" (* 1000.0 (float-time (time-subtract finish start)))) eo2-times))
      (let ((modified (sort (mapcar #'car (cl-remove-if-not
                                          (lambda (entry) (eq (cadr entry) 'edited))
                                          rows))
                            #'string<)))
        (eo2-check (equal modified (cl-loop for index below 20
                                           collect (format "f%04d.txt" index)))
                   (list (length rows) modified))
        (list (length rows) modified)))))

(defun eo2-yes (&rest _) "yes")

(defun eo2-recover (case)
  (let ((auto-save-file-name-transforms nil)
        (display-buffer-overriding-action
         (if (equal case "recover") display-buffer-overriding-action
           '(display-buffer-same-window)))
        (file (eo2-file "recover.txt")))
    (require 'dired)
    (eo2-install-probes case)
    (advice-add 'read-answer :override #'eo2-yes)
    (unwind-protect
        (eo2-time "recover" (recover-file file))
      (advice-remove 'read-answer #'eo2-yes))
    (eo2-check (and (equal buffer-file-name file) (buffer-modified-p))
               (list buffer-file-name (buffer-modified-p)))
    (list (buffer-size) (secure-hash 'sha256 (current-buffer))
          (and (buffer-modified-p) t))))

(defun eo2-report ()
  (dolist (probe eo2-probes)
    (advice-remove (aref (car probe) 0) (cdr probe)))
  (dolist (probe eo2-probes)
    (let ((record (car probe)))
      (princ (format "EO2 PROBE %s %d %.6f %s %s\n"
                     (aref record 0) (aref record 1) (aref record 2)
                     (if (aref record 4) "bytecode" "other")
                     (or (aref record 3) "-")))))
  (dolist (entry (append (nreverse eo2-times) eo2-details))
    (princ (format "EO2 METRIC %s %.6f\n" (car entry) (cdr entry)))))

(defun eo2-main (case)
  (setq temporary-file-directory (file-name-as-directory (getenv "TMPDIR"))
        eo2-profile (getenv "EO2_PROFILE"))
  (let ((result
         (unwind-protect
             (pcase case
               ((or "large" "long") (eo2-large case))
               ("autosave" (eo2-autosave))
               ((or "backup-rename" "backup-copy") (eo2-backup case))
               ("filter" (eo2-filter))
               ((or "rpc" "rpc-ascii") (eo2-rpc case))
               ((or "ime" "skk") (eo2-ime case))
               ("vc" (eo2-vc))
               ((or "recover" "recover-same-window") (eo2-recover case))
               ("quail-unread"
                (let ((unread-command-events (list (cons 'no-record ?a))))
                  (list (read-key-sequence nil))))
               (_ (error "Unknown census case: %s" case)))
           (eo2-report))))
    (princ "EO2 RESULT ")
    (prin1 result)
    (terpri)))
