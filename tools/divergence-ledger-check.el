;;; divergence-ledger-check.el --- Check GNU divergence records -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(defconst divergence-ledger--gnu-bindings
  (let ((names (make-hash-table :test #'equal)))
    (mapatoms (lambda (sym)
                (when (or (fboundp sym) (boundp sym))
                  (puthash (symbol-name sym) t names))))
    names)
  "Names bound at startup, before the checker loads any libraries.")

(require 'cl-lib)
(require 'subr-x)

(defconst divergence-ledger--root
  (file-name-directory (directory-file-name
                        (file-name-directory (or load-file-name buffer-file-name)))))

(defvar divergence-ledger--findings 0)
(defvar divergence-ledger--checked 0)

(defun divergence-ledger--report (source format-string &rest args)
  (cl-incf divergence-ledger--findings)
  (princ (format "%s: %s\n" source (apply #'format format-string args))))

(defmacro divergence-ledger--with-file (path &rest body)
  (declare (indent 1))
  `(with-temp-buffer
     (insert-file-contents ,path)
     ,@body))

(defun divergence-ledger--words (value)
  (split-string (or value "") "[ \t]+" t))

(defun divergence-ledger--entry (path ids tests)
  (cl-incf divergence-ledger--checked)
  (divergence-ledger--with-file path
    (let ((fields (make-hash-table :test #'equal))
          (sections (make-hash-table :test #'equal))
          (non-gnu (make-hash-table :test #'equal))
          (case-fold-search nil)
          (name (file-name-nondirectory path)))
      (while (and (not (eobp)) (not (looking-at "^\\*+ ")))
        (when (looking-at "^#\\+\\([A-Z-]+\\):[ \t]*\\(.*\\)$")
          (let ((key (match-string 1))
                (value (string-trim (match-string 2))))
            (if (equal key "NOT-IN-GNU")
                (if (and (string-match "\\`\\([^ \t]+\\)[ \t]+\\(.+\\)\\'" value)
                         (not (gethash (match-string 1 value) non-gnu)))
                    (puthash (match-string 1 value) (match-string 2 value) non-gnu)
                  (divergence-ledger--report path "invalid or duplicate #+NOT-IN-GNU: %s" value))
              (when (gethash key fields)
                (divergence-ledger--report path "duplicate #+%s" key))
              (puthash key value fields))))
        (forward-line 1))
      (while (re-search-forward "^\\* +\\(.+\\)$" nil t)
        (let* ((title (string-trim (match-string 1)))
               (start (line-beginning-position 2))
               (end (save-excursion
                      (if (re-search-forward "^\\* " nil t)
                          (line-beginning-position)
                        (point-max)))))
          (when (gethash title sections)
            (divergence-ledger--report path "duplicate section %s" title))
          (puthash title (string-trim (buffer-substring-no-properties start end))
                   sections)))
      (dolist (key '("ID" "TITLE" "STATUS" "SCOPE" "SYMBOLS" "DECIDED" "TESTS"))
        (when (string-empty-p (gethash key fields ""))
          (divergence-ledger--report path "missing #+%s" key)))
      (dolist (section '("GNU behaviour" "NeLisp behaviour" "Reason"
                         "User-visible impact" "How to detect it from Lisp"))
        (when (string-empty-p (gethash section sections ""))
          (divergence-ledger--report path "missing or empty section %s" section)))
      (let ((id (gethash "ID" fields))
            (status (gethash "STATUS" fields))
            (scope (divergence-ledger--words (gethash "SCOPE" fields)))
            (symbols (divergence-ledger--words (gethash "SYMBOLS" fields)))
            (decided (gethash "DECIDED" fields)))
        (unless (string-match "\\`\\([0-9]\\{4\\}\\)-[a-z0-9]+\\(?:-[a-z0-9]+\\)*\\.org\\'" name)
          (divergence-ledger--report path "filename must be NNNN-short-slug.org"))
        (when (and id (not (string-empty-p id)))
          (unless (and (string-match "\\`[0-9]\\{4\\}\\'" id)
                       (string-prefix-p (concat id "-") name))
            (divergence-ledger--report path "ID %s does not match filename" id))
          (if-let* ((prior (gethash id ids)))
              (divergence-ledger--report path "duplicate ID %s (also %s)" id prior)
            (puthash id path ids)))
        (when (and status (not (member status '("intentional" "temporary" "profile-specific"))))
          (divergence-ledger--report path "invalid status %s" status))
        (when (and (equal status "temporary")
                   (string-empty-p (gethash "REVISIT" fields "")))
          (divergence-ledger--report path "temporary entry requires #+REVISIT"))
        (when (and scope
                   (not (and (member (car scope) '("NeLisp" "nemacs"))
                             (cdr scope)
                             (cl-every (lambda (profile)
                                         (member profile '("LP64" "W32" "MCU-16" "MCU-32")))
                                       (cdr scope))
                             (equal scope (delete-dups (copy-sequence scope))))))
          (divergence-ledger--report path "invalid #+SCOPE"))
        (when (and decided (not (string-empty-p decided))
                   (not (or (equal decided "pending owner confirmation")
                            (string-match-p
                             "\\`[^ \t].*[ \t][0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\(?:[ \t].*\\)?\\'"
                             decided))))
          (divergence-ledger--report path "#+DECIDED requires a decision maker and ISO date"))
        (dolist (symbol symbols)
          (unless (or (gethash symbol divergence-ledger--gnu-bindings)
                      (gethash symbol non-gnu))
            (divergence-ledger--report path "GNU 31.1 has no binding for %s. Supply #+NOT-IN-GNU with a reason" symbol)))
        (maphash (lambda (symbol _)
                   (unless (and (member symbol symbols)
                                (not (gethash symbol divergence-ledger--gnu-bindings)))
                     (divergence-ledger--report path "unused #+NOT-IN-GNU for %s" symbol)))
                 non-gnu)
        (dolist (test (divergence-ledger--words (gethash "TESTS" fields)))
          (unless (gethash test tests)
            (divergence-ledger--report path "unknown test %s" test)))))))

(defun divergence-ledger--lines (path regexp visit)
  "Call VISIT with each matching line's first group and line number."
  (divergence-ledger--with-file path
    (let ((case-fold-search nil))
      (while (re-search-forward regexp nil t)
        (funcall visit (match-string-no-properties 1) (line-number-at-pos))))))

(defun divergence-ledger--test-files ()
  (append (directory-files-recursively "test" "\\.el\\'")
          (cl-remove-if-not (lambda (file) (string-match-p "/test/" file))
                            (directory-files-recursively "packages" "\\.el\\'"))))

(defun divergence-ledger--scan-tests (tests record)
  (dolist (path (divergence-ledger--test-files))
    (unless (string-match-p "/fixtures/" path)
      (let ((par (string-match-p "\\`test/par-[^/]+\\.el\\'" path))
            (shadow (equal path "test/nelisp-shadow-differential-cases.el")))
        (when par
          (puthash (concat "par:" (file-name-base path)) t tests))
        (divergence-ledger--lines
            path
            (concat "^\\s-*(\\(?:ert-deftest\\|[a-zA-Z0-9/-]+-deftest\\)"
                    "[ \t\n]+\\([^() \t\n]+\\)")
          (lambda (name _line) (puthash (concat "ert:" name) t tests)))
        (divergence-ledger--lines
            path
            (concat "^\\(.*PARITY-TOLERANCE.*"
                    "\\|[^;\n]*:expected-result\\_>"
                    "\\|.*\\(?:skip-unless\\|ert-skip\\).*"
                    "\\(?:known[- ]\\(?:defect\\|divergence\\)\\|GNU .*\\(?:differ\\|mismatch\\)\\)"
                    (when par "\\|.*KNOWN-DIV.*\\|.*(row \"KD .*")
                    (when shadow
                      (concat "\\|.*NOT compared.*\\|.*NOT a case.*\\|.*PAYLOAD is build-variant.*"
                              "\\|.*echo gap is a real divergence.*\\|.*No form here reads the clock.*"))
                    "\\)")
          (lambda (source line)
            (let* ((location (format "%s:%d" path line))
                   (prefix (cond
                            ((string-match-p "PARITY-TOLERANCE" source) "test-tolerance/")
                            ((string-match-p ":expected-result" source) "ert-expected/")
                            (t "note/"))))
              (unless (and (equal prefix "ert-expected/")
                           (save-excursion
                             (eq (ignore-errors (read (current-buffer))) :passed)))
                (funcall record (concat prefix location) location)))))))))

(defun divergence-ledger--scan-list (path prefix record)
  (divergence-ledger--lines path "^[ \t]*\\([^# \t\n][^\n]*\\)$"
    (lambda (name line)
      (funcall record (concat prefix (string-trim name)) (format "%s:%d" path line)))))

(defun divergence-ledger--find-form (regexp)
  (goto-char (point-min))
  (re-search-forward regexp)
  (beginning-of-line)
  (read (current-buffer)))

(defun divergence-ledger--scan-tolerances (tests record)
  (let ((par-known "tools/ai/selfgate/par-known-failures.txt")
        (par-runner "tools/ai/selfgate/run-par-dump-rows.py")
        (fuzzer "tools/nelisp-parity-fuzz.el"))
    (divergence-ledger--scan-list par-known "par-allow/"
      (lambda (key source)
        (unless (gethash (concat "par:" (substring key (length "par-allow/"))) tests)
          (divergence-ledger--report source "unknown row in %s" key))
        (funcall record key source)))
    (with-temp-buffer
      (if (eql (call-process "python3" nil t nil par-runner "--list-excluded" "--root" ".") 0)
          (dolist (name (split-string (buffer-string) "\n" t))
            (funcall record (concat "par-skip/" name) par-runner))
        (divergence-ledger--report par-runner "could not enumerate excluded rows")))
    (dolist (path (directory-files "test" nil "\\`par-.*\\.old[0-9]+\\'"))
      (funcall record (concat "par-oracle/" path) (concat "test/" path)))
    (let ((path "tools/substrate-parity-accepted.el"))
      (divergence-ledger--with-file path
        ;; These keys hold tabs, which separate the index's columns: write them as "|" there.
        (dolist (key (plist-get (read (current-buffer)) :keys))
          (funcall record (concat "substrate-allow/" (string-replace "\t" "|" key)) path))))
    (divergence-ledger--scan-list "tools/parity-fuzz-known-divergences.txt" "fuzz-disagreement/" record)
    (divergence-ledger--scan-list "tools/parity-fuzz-known-hangs.txt" "fuzz-hang/" record)
    (divergence-ledger--lines fuzzer "^ +\\( *(string-match-p \"aborted without signal\"\\)"
      (lambda (_source line)
        (let ((location (format "%s:%d" fuzzer line)))
          (funcall record (concat "fuzz-abort/" location) location))))
    (divergence-ledger--with-file fuzzer
      (let ((skip (divergence-ledger--find-form "^(defconst nelisp-parity-fuzz--skip\\_>"))
            (gap (divergence-ledger--find-form "^(defun nelisp-parity-fuzz--gap\\_>")))
        (dolist (name (cadr (nth 2 skip)))
          (funcall record (concat "fuzz-skip/" (symbol-name name)) (concat fuzzer ":152")))
        (dolist (clause (cdr (assq 'cond (cdddr gap))))
          (unless (eq (car clause) t)
            (funcall record
                     (concat "fuzz-mask/"
                             (substring (secure-hash 'sha256 (prin1-to-string (car clause))) 0 16))
                     (concat fuzzer ":230"))))))))

(defun divergence-ledger--issue-p (ref)
  (or (string-match-p "\\`https://github\\.com/[^/ \t]+/[^/ \t]+/issues/[1-9][0-9]*\\'" ref)
      (when (string-match "\\`\\(\\(?:bench/census\\|docs\\)/[-a-zA-Z0-9_./]+\\.md\\)#\\([-a-z0-9]+\\)\\'" ref)
        (let ((path (match-string 1 ref))
              (heading (match-string 2 ref)))
          (and (not (member ".." (split-string path "/")))
               (file-regular-p path)
               (divergence-ledger--with-file path
                 (let ((case-fold-search t))
                   (re-search-forward (concat "^#+ " (regexp-quote heading) "[ \t]*$") nil t))))))))

(defun divergence-ledger--references (sources ids)
  (let ((index "tools/divergence-tolerances.tsv")
        (line 0)
        (seen (make-hash-table :test #'equal))
        (issues (make-hash-table :test #'equal)))
    (divergence-ledger--with-file index
      (dolist (raw (split-string (buffer-string) "\n"))
        (cl-incf line)
        (unless (or (string-empty-p (string-trim raw)) (string-prefix-p "#" raw))
          (let* ((fields (split-string raw "\t"))
                 (key (nth 0 fields))
                 (kind (nth 1 fields))
                 (ref (nth 2 fields))
                 (location (format "%s:%d" index line)))
            (cond
             ((or (/= (length fields) 3) (string-empty-p key))
              (divergence-ledger--report location "expected key, kind and reference"))
             ((gethash key seen)
              (divergence-ledger--report location "duplicate tolerance %s" key))
             (t
              (puthash key t seen)
              (unless (gethash key sources)
                (divergence-ledger--report location "no live tolerance for %s" key))
              (unless
                  (pcase kind
                    ("ledger" (gethash ref ids))
                    ("known-defect"
                     (let ((valid (gethash ref issues 'unchecked)))
                       (if (eq valid 'unchecked)
                           (puthash ref (divergence-ledger--issue-p ref) issues)
                         valid)))
                    ((or "environment" "control")
                     (and (not (string-empty-p (string-trim ref)))
                          (not (string-match-p
                                (concat "\\`\\(?:\\(?:par-allow\\|par-oracle\\|fuzz-disagreement\\|"
                                        "fuzz-mask\\|fuzz-abort\\|substrate-allow\\|"
                                        "test-tolerance\\)/\\|"
                                        ;; A parity row prints the report and compares it with GNU,
                                        ;; so an expected failure declared there tolerates nothing.
                                        "ert-expected/\\(?:[^t]\\|test/[^p]\\)\\)")
                                key))))
                    (_ nil))
                (divergence-ledger--report location "invalid %s reference for %s: %s" kind key ref))))))))
    (let (unrecorded)
      (maphash (lambda (key source)
                 (unless (gethash key seen) (push (cons key source) unrecorded)))
               sources)
      (dolist (item (sort unrecorded (lambda (a b) (string< (car a) (car b)))))
        (divergence-ledger--report (cdr item) "unrecorded tolerance %s" (car item))))))

(defun divergence-ledger-check ()
  "Verify the ledger and parity exceptions from the source checkout."
  (let ((default-directory divergence-ledger--root)
        (ids (make-hash-table :test #'equal))
        (tests (make-hash-table :test #'equal))
        (sources (make-hash-table :test #'equal))
        (divergence-ledger--findings 0)
        (divergence-ledger--checked 0))
    (if (not (and noninteractive (equal emacs-version "31.1")
                  (string-match-p "GNU Emacs" (emacs-version))))
        (divergence-ledger--report "divergence-ledger" "requires GNU Emacs 31.1 --batch -Q")
      (let ((record (lambda (key source)
                      (cl-incf divergence-ledger--checked)
                      (if (gethash key sources)
                          (divergence-ledger--report source "duplicate tolerance %s" key)
                        (puthash key source sources)))))
        (divergence-ledger--scan-tests tests record)
        (dolist (path (directory-files "docs/divergences" nil "\\.org\\'"))
          (divergence-ledger--entry (concat "docs/divergences/" path) ids tests))
        (divergence-ledger--scan-tolerances tests record)
        (divergence-ledger--references sources ids)))
    (princ (format "GATE-COUNT checked=%d findings=%d\n"
                   divergence-ledger--checked divergence-ledger--findings))
    (kill-emacs (if (zerop divergence-ledger--findings) 0 1))))

;;; divergence-ledger-check.el ends here
