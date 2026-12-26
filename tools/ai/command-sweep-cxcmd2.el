;;; command-sweep.el --- Batch probes for interactive commands -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)

(defconst cxcmd2-root
  (expand-file-name "../.." (file-name-directory load-file-name)))

(defun cxcmd2-add-runtime-source-paths ()
  (let ((root (and (getenv "GNU_SRC")
                   (expand-file-name "lisp" (getenv "GNU_SRC")))))
    (when (and root (file-directory-p root))
      (let ((pending (list root)) (seen nil))
        (while pending
          (let ((dir (pop pending)))
            (unless (member dir seen)
              (push dir seen)
              (unless (member dir load-path)
                (setq load-path (append load-path (list dir))))
              (dolist (child (directory-files dir t "^[^.]" t))
                (when (file-directory-p child) (push child pending))))))))))

(when (featurep 'nelisp-emacs)
  (cxcmd2-add-runtime-source-paths)
  (let ((root (expand-file-name "../.." (file-name-directory load-file-name))))
    (dolist (relative '("packages/emacs-lib-core/src/emacs-process.el"
                        "packages/emacs-lib-core/src/emacs-command-loop.el"
                        "packages/emacs-lib-core/src/emacs-command-loop-builtins.el"
                        "packages/emacs-lib-core/src/emacs-subr-extras.el"
                        "packages/emacs-lib-core/src/emacs-cc-coding-3.el"
                        "packages/emacs-lib-core/src/emacs-minibuffer.el"
                        "packages/emacs-lib-bridges/src/nelisp-emacs-org-bridge.el"))

      (let ((source (expand-file-name relative root)))
        (when (file-readable-p source) (load-file source))))))

(defconst cxcmd2-excluded '("textmodes/" "org/" "progmodes/" "net/"))
(defconst cxcmd2-known
  '(sort-lines sort-numeric-fields sort-fields sort-columns align-regexp
    delete-rectangle open-rectangle clear-rectangle string-rectangle
    yank-rectangle kill-rectangle copy-rectangle-to-register
    point-to-register jump-to-register view-register
    bookmark-set bookmark-jump bookmark-delete bookmark-rename
    calc calc-dispatch calc-eval calc-grab-region calc-grab-string
    calendar calendar-goto-date calendar-backward-month calendar-forward-month
    calendar-cursor-to-visible-date calendar-print-day-of-year
    tabulated-list-sort tabulated-list-revert
    picture-mode picture-forward-column picture-backward-column
    table-insert table-recognize table-unrecognize
    ediff-buffers ediff-files ediff-current-file ediff-revision
    Info-goto-node Info-index Info-menu Info-search
    man apropos apropos-command apropos-variable apropos-library
    list-bookmarks bookmark-bmenu-list insert-register view-buffer
    count-words-region count-matches occur flush-lines keep-lines
    replace-string replace-regexp query-replace query-replace-regexp
    transpose-lines transpose-words transpose-sentences transpose-paragraphs
    forward-page backward-page narrow-to-region widen
    indent-region fill-region center-region capitalize-region
    upcase-region downcase-region delete-duplicate-lines
    shell-command shell-command-on-region grep find-grep-dired
    hexl-mode hexl-insert-hex-string
    what-line what-cursor-position describe-bindings describe-key
    describe-function describe-variable describe-mode describe-syntax
    list-tags list-faces-display list-colors-display
    set-register insert-register append-to-register prepend-to-register
    copy-to-register append-to-buffer prepend-to-buffer
    bookmark-save bookmark-load bookmark-locate
    calendar-ical-import-file calendar-export-plymouth
    table-cell-forward table-cell-backward table-insert-row
    table-insert-column table-delete-row table-delete-column
    ediff-buffers3 ediff-files3 ediff-merge-buffers ediff-merge-files
    info info-emacs-manual info-lookup-symbol))

(defun cxcmd2-autoload-command-p (sym)
  (let* ((fn (symbol-function sym))
         (file (and (consp fn) (eq (car fn) 'autoload) (nth 1 fn))))
    (and file
         (let ((path (or (locate-library file) file)))
           (not (cl-some (lambda (part) (string-match-p (regexp-quote part) path))
                         cxcmd2-excluded))))))

(defun cxcmd2-list ()
  (let (names chosen)
    (mapatoms (lambda (s) (when (and (commandp s) (cxcmd2-autoload-command-p s))
                            (push (symbol-name s) names)))
              obarray)
    (setq names (delete-dups names))
    (dolist (s cxcmd2-known)
      (when (member (symbol-name s) names)
        (setq chosen (append chosen (list (symbol-name s))))))
    (dolist (s (sort names #'string<))
      (unless (member s chosen) (setq chosen (append chosen (list s)))))
    (dolist (s chosen) (princ (format "%s\n" s)))))

(defun cxcmd2-prepare (command)
  (let ((name (symbol-name command)))
    (cond ((string-match-p "\\`\\(?:calendar\\|diary\\)" name)
           (require 'calendar) (calendar))
          ((string-match-p "\\`\\(?:calc\\|calculator\\)" name)
           (require 'calc) (calc-mode))
          ((string-match-p "\\`\\(?:Info\\|info\\)" name)
           (require 'info)
           (let ((emacs (executable-find "emacs")))
             (when emacs
               (setq Info-directory-list
                     (list (expand-file-name "../share/info/"
                                             (file-name-directory (file-truename emacs)))))))
           (with-current-buffer (get-buffer-create "*info*")
             (erase-buffer) (insert "* Menu:\n* Top::\n") (Info-mode)))
          ((string-match-p "\\`table-" name)
           (require 'table) (with-current-buffer (get-buffer-create "*cxcmd2*")
                              (erase-buffer) (insert "| a | b |\n|---+---|\n| c | d |\n") (table-mode)))
          ((string-match-p "\\`picture-" name) (picture-mode))
          ((string-match-p "\\`tabulated-list-" name) (tabulated-list-mode))
          (t (fundamental-mode)))
    (when (equal name "apropos-local-value")
      (setq-local buffer-display-time "cxcmd2-local-value-probe"))
    (unless (string-match-p "\\`\\(?:calendar\\|calc\\|Info\\|info\\)" name)
      (erase-buffer)
      (insert "gamma  30\nalpha  10\nbeta   2\n"))
    (when (string-prefix-p "bookmark-" name)
      (require 'bookmark)
      (setq bookmark-default-file
            (expand-file-name (concat "bookmarks-" name) "/tmp/cxcmd2-sandbox"))
      (when (file-exists-p bookmark-default-file)
        (delete-file bookmark-default-file))
      (setq bookmark-alist nil)
      (let ((visited (expand-file-name (concat name ".txt")
                                       "/tmp/cxcmd2-sandbox")))
        (set-visited-file-name visited t)
        (let ((inhibit-message t))
          (write-region (point-min) (point-max) visited nil 'silent)))
      (bookmark-set (if (equal name "bookmark-set-no-overwrite") "seed" "node"))
      (when (equal name "bookmark-load")
        (let ((inhibit-message t) (message-log-max nil))
          (bookmark-save nil bookmark-default-file))))
    (goto-char (point-min))
    (set-mark (point-max))
    (setq mark-active t transient-mark-mode t)
    (set-match-data nil)
    (setq current-prefix-arg nil prefix-arg nil)
    (when (string-match-p "\\`\\(?:delete-rectangle\\|open-rectangle\\|clear-rectangle\\|string-rectangle\\|kill-rectangle\\|copy-rectangle\\)" name)
      (goto-char (point-min)) (forward-char 2) (set-mark (+ (point) 8)))))

(defun cxcmd2-canonicalize-message (text)
  "Merge adjacent runs of equal text properties in message TEXT."
  (let* ((plain (substring-no-properties text))
         (length (length text))
         (start 0)
         (properties (and (> length 0) (text-properties-at 0 text)))
         (runs nil))
    (dotimes (position length)
      (let ((next (text-properties-at position text)))
        (unless (equal next properties)
          (when (and properties (< start position))
            (push (list start position properties) runs))
          (setq start position properties next))))
    (when (and properties (< start length))
      (push (list start length properties) runs))
    (dolist (run (nreverse runs))
      (add-text-properties (nth 0 run) (nth 1 run) (nth 2 run) plain))
    plain))
(defun cxcmd2-run (name)
  (let* ((command (intern name)) (messages nil) (err nil) (command-match-data nil)
         (add-log-full-name "Cxcmd2 User")
         (add-log-mailing-address "cxcmd2@example.invalid")
         (ring-bell-function #'ignore)
         (last-nonmenu-event (if (string-prefix-p "bookmark-" name)
                                 ?a last-nonmenu-event))
         (answers
          (cond
           ((equal name "apropos-documentation")
            '("cxcmd2-no-such-doc-27e1" "needle" "replacement" "" t 1))
           ((member name '("apropos" "apropos-command" "apropos-function"))
            '("sort-lines" "needle" "replacement" "" t 1))
           ((member name '("apropos-variable" "apropos-user-option"))
            '("fill-column" "needle" "replacement" "" t 1))
           ((equal name "apropos-local-variable")
            '("tab-width" "needle" "replacement" "" t 1))
           ((equal name "apropos-local-value")
            '("cxcmd2-local-value-probe" "needle" "replacement" "" t 1))
           ((equal name "apropos-value")
            '("cxcmd2-no-such-value-27e1" "needle" "replacement" "" t 1))
           ((equal name "benchmark") '("(+ 1 1)"))
           (t '("node" "needle" "replacement" "" t 1))))
         (rng-state 1)
         (unread-command-events
          (cond ((equal name "calc-dispatch") (list ?x))
                ((equal name "Helper-help") (list ?c ?q))
                ((equal name "Helper-describe-bindings") (list ?q))
                ((string-prefix-p "5x5-crack-" name) (list ?q))))
         (exec-directory
          (let ((emacs (executable-find "emacs")))
            (and emacs (expand-file-name
                        (format "../libexec/emacs/%s/%s/"
                                emacs-version system-configuration)
                        (file-name-directory (file-truename emacs))))))
         (doc-directory
          (let ((emacs (executable-find "emacs")))
            (and emacs
                 (expand-file-name
                  (format "../share/emacs/%s/etc/" emacs-version)
                  (file-name-directory (file-truename emacs))))))
         (lisp-directory
          (if (featurep 'nelisp-emacs)
              (let ((source (getenv "GNU_SRC")))
                (and source (file-name-as-directory
                            (expand-file-name "lisp" source))))
            lisp-directory))
         (Info-directory-list
          (let ((emacs (executable-find "emacs")))
            (and emacs
                 (list (expand-file-name "../share/info/"
                                         (file-name-directory (file-truename emacs)))))))
         (read-buffer-function
          (lambda (_prompt default &optional _require-match _predicate)
            (cond ((bufferp default) (buffer-name default))
                  ((stringp default) default)
                  ((consp default) (car default))
                  (t "*cxcmd2*")))))
    (when (equal name "benchmark")
      (require 'benchmark)
      (fset 'benchmark-call (lambda (&rest _) '(0.125 0 0))))
    (cl-labels ((answer (&rest _) (if answers (pop answers) "")))
    (condition-case e
        (progn
          (when (get-buffer "*Messages*")
            (with-current-buffer "*Messages*" (let ((inhibit-read-only t)) (erase-buffer))))
          (unless (commandp command) (error "Not a command: %s" name))
          (cxcmd2-prepare command)
          (when (equal name "apropos-value") (require 'apropos))
          (when (equal name "authinfo-mode") (require 'auth-source))
          (when (featurep 'nelisp-emacs)
            (load-file (expand-file-name
                        "packages/emacs-lib-bridges/src/nelisp-emacs-org-bridge.el"
                        cxcmd2-root)))
          (cl-letf
 (((symbol-function 'read-string) #'answer)
                    ((symbol-function 'read-from-minibuffer) #'answer)
                    ((symbol-function 'read-file-name)
                     (lambda (&rest _)
                       (if (equal name "bookmark-load") bookmark-default-file
                         (expand-file-name (concat "input-" name)
                                           "/tmp/cxcmd2-sandbox"))))
                    ((symbol-function 'completing-read) #'answer)
                    ((symbol-function 'read-number) (lambda (&rest _) 1))
                    ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                    ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                    ((symbol-function 'read-char-choice) (lambda (&rest _) ?y))
                    ((symbol-function 'random)
                     (lambda (&optional limit)
                       (setq rng-state (mod (+ (* rng-state 1103515245) 12345) 2147483648))
                       (if (and (integerp limit) (> limit 0))
                           (% rng-state limit) rng-state)))
                    ((symbol-function 'message) (lambda (fmt &rest args)
                                                  (save-match-data
                                                    (push (cxcmd2-canonicalize-message (apply #'format fmt args)) messages)))))
            (set-match-data nil)
            (let ((this-command command) (last-command nil))
              (unwind-protect
                  (let ((obarray
                         (if (equal name "apropos-value")
                             (let ((table (make-vector 127 0)))
                               (set (intern "cxcmd2-value-probe" table) '(probe))
                               table)
                           obarray)))
                    (call-interactively command))

                (setq command-match-data (match-data t))))))
      (error (setq err (error-message-string e))))
    (let ((buf (current-buffer)))
      (prin1 (list :command name :text (with-current-buffer buf
                                       (buffer-substring-no-properties (point-min) (point-max)))
                   :point (point) :mark (mark t) :kill (and kill-ring (car kill-ring))
                   :messages (nreverse messages) :match-data command-match-data
                   :mode major-mode :mode-vars
                   (list indent-tabs-mode tab-width fill-column case-fold-search
                         (and (boundp 'overwrite-mode) overwrite-mode))
                   :error err))
      (terpri)))))

(when (equal (car command-line-args-left) "--") (pop command-line-args-left))
(unless (member (car command-line-args-left) '("--eval" "-eval"))
  (if (member "--list" command-line-args-left)
      (cxcmd2-list)
    (when (car command-line-args-left)
      (with-current-buffer (get-buffer-create "*cxcmd2*")
        (cxcmd2-run (car command-line-args-left))))))


;;; command-sweep.el ends here