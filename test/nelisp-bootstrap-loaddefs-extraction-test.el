;;; nelisp-bootstrap-loaddefs-extraction-test.el --- loaddefs bootstrap extraction -*- lexical-binding: t; -*-

(require 'ert)
(require 'seq)
(let ((root (expand-file-name ".."
                              (file-name-directory (or load-file-name buffer-file-name)))))
  (add-to-list 'load-path (expand-file-name "scripts" root))
  (add-to-list 'load-path (expand-file-name "src" root)))
(load (expand-file-name "../scripts/build-nelisp-bootstrap.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)

(defconst nelisp-bootstrap-loaddefs-test--missing-functions
  '(LaTeX-mode TeX-mode bovine-grammar-mode browse-web cancel-debug-watch
    canlock-verify command-apropos customize-changed-options customize-variable
    customize-variable-other-window debug-watch delphi-mode
    describe-editorconfig-properties ebnf-despool edebug-defun edit-picture
    eglot-update erc-select ert etc-authors-mode ff-find-related-file
    ff-mouse-find-other-file ff-mouse-find-other-file-other-window ffap
    global-ede-mode gnus-agent-batch gnus-agent-batch-fetch
    gnus-agent-regenerate gnus-agentize gnus-article-outlook-deuglify-article
    gnus-article-outlook-rearrange-citation
    gnus-article-outlook-repair-attribution gnus-article-outlook-unwrap-lines
    gnus-batch-kill gnus-batch-score gnus-bookmark-bmenu-list gnus-bookmark-jump
    gnus-bookmark-set gnus-button-reply gnus-cache-generate-active
    gnus-cache-generate-nov-databases gnus-child gnus-child-no-server
    gnus-child-unplugged gnus-delay-send-queue gnus-draft-reminder
    gnus-face-from-file gnus-fetch-group gnus-fetch-group-other-frame
    gnus-group-split-setup gnus-group-split-update
    gnus-insert-random-x-face-header gnus-jog-cache
    gnus-mailing-list-insinuate gnus-mailing-list-mode gnus-msg-mail
    gnus-no-server gnus-other-frame gnus-outlook-deuglify-article gnus-plugged
    gnus-random-face gnus-random-x-face gnus-read-ephemeral-emacs-bug-group
    gnus-registry-initialize gnus-score-mode gnus-sieve-article-add-rule
    gnus-sieve-generate gnus-sieve-update gnus-slave gnus-slave-no-server
    gnus-slave-unplugged gnus-treat-from-gravatar gnus-treat-from-picon
    gnus-treat-mail-gravatar gnus-treat-mail-picon
    gnus-treat-newsgroups-picon gnus-unplugged gnus-update-format
    gnus-x-face-from-file highlight-lines-matching-regexp highlight-phrase
    highlight-regexp highlight-symbol-at-point holiday-list image-dired
    image-dired-setup-dired-keybindings irc iswitchb-mode javascript-mode
    manual-entry modula-2-mode name-last-kbd-macro nndiary-generate-nov-databases
    nnfolder-generate-active-file nnml-generate-nov-databases outlineify-sticky
    outlinify-sticky pending-delete-mode plain-TeX-mode recentf regexp-builder
    run-lisp run-lua run-octave secrets-show-secrets semantic-mode shortdoc
    smiley-buffer smiley-region spam-initialize spam-report-agentize
    spam-report-deagentize spam-report-process-queue speedbar-frame
    speedbar-window srecode-template-mode srt-mode toggle-option trace-function
    tumme turn-on-flyspell turn-on-gnus-dired-mode unhighlight-regexp url-mail
    wisent-grammar-mode xml-mode zone-mode)
  "Round 2 GNU loaddefs registrations that were absent from the candidate.")

(defun nelisp-bootstrap-loaddefs-test--registration-names (form)
  "Return registration names nested anywhere in emitted loaddefs FORM."
  (let ((name (nelisp-bootstrap--loaddefs-registration-name form)))
    (if name
        (list name)
      (when (consp form)
        (apply #'append
               (mapcar #'nelisp-bootstrap-loaddefs-test--registration-names
                       form))))))

(ert-deftest nelisp-bootstrap-emits-the-gnu-missing-loaddefs-corpus ()
  (let* ((file (expand-file-name "vendor/emacs-lisp/loaddefs.el"
                                 nelisp-bootstrap-repo-root))
         (source (nelisp-bootstrap--early-gnu-source
                  file "vendor/emacs-lisp/loaddefs.el"))
         (forms (with-temp-buffer
                  (insert source)
                  (goto-char (point-min))
                  (let ((read-eval nil) forms)
                    (condition-case nil
                        (while t (push (read (current-buffer)) forms))
                      (end-of-file nil))
                    (nreverse forms))))
         (actual (cl-remove-duplicates
                  (apply #'append
                         (mapcar #'nelisp-bootstrap-loaddefs-test--registration-names
                                 forms))
                  :test #'eq))
         (affected (sort (cl-remove-if-not
                          (lambda (name)
                            (memq name nelisp-bootstrap-loaddefs-test--missing-functions))
                          actual)
                         (lambda (left right)
                           (string< (symbol-name left) (symbol-name right)))))
         (digest (secure-hash 'sha256
                              (mapconcat #'symbol-name affected "\n"))))
    (should (= (length affected) 127))
    (should (equal digest
                   "5706eb409efb92a89341540257ae851194b2ff5121a542f556ee683809aebaa7"))))

(ert-deftest nelisp-bootstrap-loaddefs-extracts-registration-forms-in-source-order ()
  (let* ((source (concat
                  "(defun already-loaded () t)\n"
                  "(autoload 'lazy-one \"one\" \"doc\" t)\n"
                  "(defalias 'alias-one 'already-loaded)\n"
                  "(define-obsolete-function-alias 'old-one 'lazy-one \"31.1\")\n"
                  "(when (and t (not nil))\n"
                  "  (function-put 'lazy-one 'completion-predicate #'ignore))\n"
                  "(setq unrelated t)\n"))
         (forms (nelisp-bootstrap--loaddefs-registration-forms source)))
    (should (equal (mapcar (lambda (form) (car (car (cddr form))))
                          (seq-take forms 3))
                   '(autoload defalias define-obsolete-function-alias)))
    (should (equal (cadr (caddr (cadr forms))) '(quote alias-one)))
    (should (memq 'function-put (flatten-tree (nth 3 forms))))
    (should (= (length forms) 4))))

(ert-deftest nelisp-bootstrap-loaddefs-folds-only-literal-build-capabilities ()
  (let* ((nelisp-test-guard-side-effect nil)
         (source (concat
                  "(when (and (featurep 'dbusbind) "
                  "(locate-library \"obsolete/iswitchb\"))\n"
                  "  (autoload 'build-present \"provider\" nil t))\n"
                  "(when (featurep 'nelisp-no-such-feature)\n"
                  "  (autoload 'build-absent \"provider\" nil t))\n"
                  "(when (progn (setq nelisp-test-guard-side-effect t) t)\n"
                  "  (autoload 'runtime-guarded \"provider\" nil t))\n"))
         (forms (nelisp-bootstrap--loaddefs-registration-forms source))
         (names (apply #'append
                       (mapcar #'nelisp-bootstrap-loaddefs-test--registration-names
                               forms))))
    (should (eq t (nelisp-bootstrap--loaddefs-build-capability
                   '(and (featurep 'dbusbind)
                         (locate-library "obsolete/iswitchb")))))
    (should (memq 'build-present names))
    (should-not (memq 'build-absent names))
    (should (memq 'runtime-guarded names))
    (should-not nelisp-test-guard-side-effect)
    (should (string-match-p "(when (progn (setq nelisp-test-guard-side-effect t) t)"
                            (prin1-to-string (car (last forms)))))))

(ert-deftest nelisp-bootstrap-loaddefs-capability-folding-preserves-runtime-branches ()
  (let* ((multiple-else
          (nelisp-bootstrap--fold-loaddefs-build-guards
           '(if runtime-condition 'then-form 'else-one 'else-two)))
         (multi-feature
          (nelisp-bootstrap--loaddefs-build-capability
           '(featurep 'dbusbind 'subfeature))))
    (should (eq :unknown multi-feature))
    (should (equal (car multiple-else)
                   '(if runtime-condition 'then-form
                       (progn 'else-one 'else-two))))))

(ert-deftest nelisp-bootstrap-loaddefs-registrations-preserve-existing-function-cells ()
  (let ((source "(autoload 'nelisp-bootstrap-test-existing \"unloaded\" nil t)\n"))
    (fset 'nelisp-bootstrap-test-existing (lambda () 'existing))
    (unwind-protect
        (let* ((forms (nelisp-bootstrap--loaddefs-registration-forms source))
               (original (symbol-function 'nelisp-bootstrap-test-existing)))
          (should (= (length forms) 1))
          (should (equal (car forms)
                         '(if (not (fboundp 'nelisp-bootstrap-test-existing))
                              (autoload 'nelisp-bootstrap-test-existing "unloaded" nil t)
                            (let ((old (symbol-function
                                        'nelisp-bootstrap-test-existing)))
                              (when (and (consp old) (eq (car old) 'autoload))
                                (defalias 'nelisp-bootstrap-test-existing
                                  (list 'autoload (quote "unloaded")
                                        (quote nil) (quote t) (quote nil))))))))
          (eval (car forms) t)
          (should (eq original (symbol-function 'nelisp-bootstrap-test-existing))))
      (fmakunbound 'nelisp-bootstrap-test-existing))))

(ert-deftest nelisp-bootstrap-loaddefs-updates-only-literal-autoload-cells ()
  (let* ((forms
          (nelisp-bootstrap--loaddefs-registration-forms
           (concat
            "(autoload 'nelisp-bootstrap-test-auto-t-nil \"provider\" nil t)\n"
            "(autoload 'nelisp-bootstrap-test-auto-t-nil \"provider\" nil nil)\n"
            "(autoload 'nelisp-bootstrap-test-auto-nil-t \"provider\" nil nil)\n"
            "(autoload 'nelisp-bootstrap-test-auto-nil-t \"provider\" nil t)\n"
            "(autoload 'nelisp-bootstrap-test-auto-modes-nil \"provider\" nil '(message-mode))\n"
            "(autoload 'nelisp-bootstrap-test-auto-modes-nil \"provider\" nil nil)\n")))
         (names '(nelisp-bootstrap-test-auto-t-nil
                  nelisp-bootstrap-test-auto-nil-t
                  nelisp-bootstrap-test-auto-modes-nil))
         (original-autoload (symbol-function 'autoload)))
    (unwind-protect
        (progn
          (dolist (name names) (when (fboundp name) (fmakunbound name)))
          (eval (nth 0 forms) t)
          (should (eq t (nth 3 (symbol-function (nth 0 names)))))
          ;; The update branch must use the literal descriptor via defalias,
          ;; not call the native autoload primitive that preserves old flags.
          (fset 'autoload (lambda (&rest _) (error "native autoload called")))
          (should (eq (nth 0 names) (eval (nth 1 forms) t)))
          (fset 'autoload original-autoload)
          (should (equal (symbol-function (nth 0 names))
                         '(autoload "provider" nil nil nil)))
          (dolist (index '(2 3 4 5)) (eval (nth index forms) t))
          (should (eq t (nth 3 (symbol-function (nth 1 names)))))
          (should (equal (symbol-function (nth 2 names))
                         '(autoload "provider" nil nil nil))))
      (fset 'autoload original-autoload)
      (dolist (name names) (when (fboundp name) (fmakunbound name))))))

(ert-deftest nelisp-bootstrap-loaddefs-autoload-update-creates-fresh-outer-list ()
  (let* ((name 'nelisp-bootstrap-test-autoload-fresh-list)
         (form (car (nelisp-bootstrap--loaddefs-registration-forms
                     "(autoload 'nelisp-bootstrap-test-autoload-fresh-list \"provider\" \"doc\" t)\n"))))
    (unwind-protect
        (progn
          (when (fboundp name) (fmakunbound name))
          (eval form t)
          (eval form t)
          (let ((first (symbol-function name)))
            (eval form t)
            (let ((second (symbol-function name)))
              (should-not (eq first second))
              (should (equal first second)))))
      (when (fboundp name) (fmakunbound name)))))

(ert-deftest nelisp-bootstrap-loaddefs-preserves-other-function-cell-kinds ()
  (let* ((names '(nelisp-bootstrap-test-auto-ordinary
                  nelisp-bootstrap-test-auto-macro
                  nelisp-bootstrap-test-auto-alias))
         (saved (mapcar (lambda (name)
                          (cons name (and (fboundp name) (symbol-function name))))
                        names))
         (native-cell (symbol-function 'car))
         (forms (nelisp-bootstrap--loaddefs-registration-forms
                 (concat
                  "(autoload 'nelisp-bootstrap-test-auto-ordinary \"p\" nil t)\n"
                  "(autoload 'nelisp-bootstrap-test-auto-macro \"p\" nil t)\n"
                  "(autoload 'nelisp-bootstrap-test-auto-alias \"p\" nil t)\n"
                  "(autoload 'car \"p\" nil t)\n"))))
    (unwind-protect
        (progn
          (fset (nth 0 names) (lambda () 'ordinary))
          (fset (nth 1 names) (cons 'macro '(lambda () nil)))
          (fset (nth 2 names) (nth 0 names))
          (let ((ordinary-cell (symbol-function (nth 0 names)))
                (macro-cell (symbol-function (nth 1 names))))
            (dolist (form forms) (eval form t))
            (should (eq ordinary-cell (symbol-function (nth 0 names))))
            (should (eq macro-cell (symbol-function (nth 1 names))))
            (should (eq (nth 0 names) (symbol-function (nth 2 names))))
            (should (eq native-cell (symbol-function 'car)))))
      (dolist (entry saved)
        (if (cdr entry)
            (fset (car entry) (cdr entry))
          (when (fboundp (car entry)) (fmakunbound (car entry))))))))

(ert-deftest nelisp-bootstrap-hoists-the-genuine-first-change-hook-initializer ()
  (let* ((file (nelisp-bootstrap--package-file "emacs-frame-builtins.el"))
         (initializer
          (nelisp-bootstrap--gnu-c-variable-initializer 'first-change-hook))
         (expected
          (nelisp-bootstrap--gnu-c-variable-initializer-from-source
           (with-temp-buffer
             (insert-file-contents
              (nelisp-bootstrap--package-file "emacs-c-vars-gnu.el"))
             (buffer-string))
           'first-change-hook))
         (nelisp-bootstrap--bytecode-directory nil)
         (output (with-temp-buffer
                   (nelisp-bootstrap--insert-bundle-member file)
                   (buffer-string)))
         (initializer-text (prin1-to-string initializer))
         (initializer-position (string-match (regexp-quote initializer-text) output))
         (consumer-position (string-match ";;; emacs-frame-builtins.el" output)))
    (should (equal initializer expected))
    (should initializer-position)
    (should consumer-position)
    (should (< initializer-position consumer-position))))

(ert-deftest nelisp-bootstrap-source-reader-rejects-incomplete-forms ()
  (should (equal (nelisp-bootstrap--read-source-forms
                  "(defun complete-form () nil)\n; trailing comment\n")
                 '((defun complete-form nil nil))))
  (should (null (nelisp-bootstrap--read-source-forms
                 " ; comment only\n \t")))
  (should-error
   (nelisp-bootstrap--loaddefs-registration-forms
    "(autoload 'incomplete \"provider\" nil t"))
  (should-error (nelisp-bootstrap--read-source-forms ")")))

(ert-deftest nelisp-bootstrap-cvar-source-reader-rejects-incomplete-forms ()
  (should-error
   (nelisp-bootstrap--gnu-c-variable-initializer-from-source
    "(if (boundp 'first-change-hook) (defvar first-change-hook nil)"
    'first-change-hook)))

(ert-deftest nelisp-bootstrap-feature-registry-source-and-forms-match ()
  (let ((source-forms
         (nelisp-bootstrap--read-source-forms
          nelisp-bootstrap--feature-registry-prologue)))
    (should (equal source-forms
                   nelisp-bootstrap--feature-registry-prologue-forms))))

(ert-deftest nelisp-bootstrap-feature-registry-preserves-native-autoload-cell ()
  (let* ((symbols '(autoload provide require locate-file nl-write-file))
         (saved (mapcar (lambda (symbol)
                          (cons symbol (and (fboundp symbol)
                                            (symbol-function symbol))))
                        symbols))
         (autoload-cell (symbol-function 'autoload)))
    (unwind-protect
        (progn
          (fset 'nl-write-file #'ignore)
          (eval (cadr nelisp-bootstrap--feature-registry-prologue-forms) t)
          (should (eq autoload-cell (symbol-function 'autoload))))
      (dolist (entry saved)
        (if (cdr entry)
            (fset (car entry) (cdr entry))
          (when (fboundp (car entry)) (fmakunbound (car entry))))))))

(provide 'nelisp-bootstrap-loaddefs-extraction-test)
;;; nelisp-bootstrap-loaddefs-extraction-test.el ends here
