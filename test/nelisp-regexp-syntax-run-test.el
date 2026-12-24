;;; nelisp-regexp-syntax-run-test.el --- live syntax-run plans -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
;; The NeLisp runtime evaluates this stdlib file lexically (887ba9aa0 captures
;; the original `modify-syntax-entry' in a closure), but the file has no cookie,
;; so a plain host `require' would evaluate it with dynamic binding.
(let ((file (locate-library "nelisp-stdlib-regexp.el")))
  (with-temp-buffer
    (insert-file-contents file)
    (let (form)
      (while (setq form (condition-case nil (read (current-buffer))
                          (end-of-file nil)))
        (eval form t)))))
(defvar regex-syntax-run-matcher)
(defvar regex-syntax-run-data-reader)
(defvar regex-syntax-run-output)

(defconst nelisp-regexp-syntax-run-test-root
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))

(ert-deftest nelisp-regexp-syntax-run-gnu-fixture ()
  "Actual matcher results equal the pinned GNU 31.1 output."
  (let ((default-directory nelisp-regexp-syntax-run-test-root))
    (should
     (equal
      (with-temp-buffer
        (let ((regex-syntax-run-matcher 'nlre-string-match)
              (regex-syntax-run-data-reader 'nlre-match-data)
              (regex-syntax-run-output (current-buffer))
              (nlre--last-buffer nil)
              (nlre--last-caps nil))
          (load (expand-file-name "test/fixtures/regex-syntax-run.el") nil t))
        (buffer-string))
      (with-temp-buffer
        (insert-file-contents "test/fixtures/regex-syntax-run.gnu-31.1.expected")
        (buffer-string))))))

(ert-deftest nelisp-regexp-syntax-run-uses-plan ()
  "Single-character alternatives bypass recursive group backtracking."
  (let ((case-fold-search nil)
        (nlre--last-buffer nil)
        (nlre--last-caps nil))
    (dolist (pattern '("\\`\\(\\sw\\|\\s_\\)*\\'"
                       "\\`\\(\\sw\\|\\s_\\)+\\'"
                       "\\`\\(?:\\sw\\|\\s_\\)*\\'"
                       "\\`\\sw*\\'"))
      (should (eq (aref (aref (nlre--compile-pattern pattern nil) 2) 0)
                  :syntax-run))
      (cl-letf (((symbol-function 'nlre--match-list)
                 (lambda (&rest _) (error "entered the backtracker"))))
        (should (eq (nlre-string-match pattern "word") 0))))))

(ert-deftest nelisp-regexp-syntax-run-live-classification ()
  "A warmed run reads the live syntax table directly, as GNU does.
GNU regex-emacs.c:5195 tests SYNTAX (c), one char-table read per character
from the table set up once per search; it never calls `char-syntax'."
  (let* ((pattern "\\`\\(\\sw\\|\\s_\\)*\\'")
         (case-fold-search nil)
         (nlre--last-buffer nil)
         (nlre--last-caps nil)
         (original (symbol-function 'char-syntax))
         (calls 0))
    (nlre-string-match pattern "a_b")
    (cl-letf (((symbol-function 'char-syntax)
               (lambda (character)
                 (setq calls (1+ calls))
                 (funcall original character))))
      (should (eq (nlre-string-match pattern "a_b") 0))
      (should (= calls 0)))
    ;; Table edits, own or inherited, are visible without recompiling.
    (let* ((parent (make-syntax-table))
           (table (make-syntax-table parent))
           (plan (vector :syntax-run '(?w) nil 0))
           (caps (vector nil))
           (nlre--syntax-table-reader (lambda () table)))
      (cl-letf (((symbol-function 'char-syntax)
                 (lambda (_) (error "Public classifier must not run for char-tables"))))
        (let ((nlre--syntax-table nil))
          (should (eq (nlre--syntax-run-plan-match plan "a" 0 1 caps) 0)))
        (aset parent ?a (string-to-syntax "_"))
        (let ((nlre--syntax-table nil))
          (should-not (nlre--syntax-run-plan-match plan "a" 0 1 caps)))
        (aset table ?a (string-to-syntax "w"))
        (let ((nlre--syntax-table nil))
          (should (eq (nlre--syntax-run-plan-match plan "a" 0 1 caps) 0)))
        (aset table ?a nil)
        (let ((nlre--syntax-table nil))
          (should-not (nlre--syntax-run-plan-match plan "a" 0 1 caps)))))
    ;; A provider whose table is not a char-table answers through its own
    ;; `char-syntax', once per character.
    (let ((nlre--syntax-table-reader (lambda () 'provider-table))
          (plan (vector :syntax-run '(?w) nil 0))
          (caps (vector nil))
          (calls 0))
      (cl-letf (((symbol-function 'char-syntax)
                 (lambda (_) (setq calls (1+ calls)) ?w)))
        (let ((nlre--syntax-table nil))
          (should (eq (nlre--syntax-run-plan-match plan "ab" 0 2 caps) 0)))
        (should (= calls 2))))))

(ert-deftest nelisp-regexp-syntax-run-rejects-unsupported-shapes ()
  "Capturing alternatives and variable-width continuations retain fallback."
  (dolist (pattern '("\\`\\(\\(\\sw\\)\\|\\s_\\)*\\'"
                     "\\`\\(\\sw\\|__\\)*\\'"
                     "\\`\\(\\sw\\|\\s_\\)*\\sw\\'"
                     "\\`\\(\\sw\\|\\s_\\)*?\\'"
                     "\\`\\(\\Sw\\|\\s_\\)*\\'"))
    (let ((plan (aref (nlre--compile-pattern pattern nil) 2)))
      (should-not (and plan (eq (aref plan 0) :syntax-run))))))

(ert-deftest nelisp-regexp-syntax-run-max-end-fallback ()
  "Bounded matching retains its ordinary continuation and anchor handling."
  (let ((case-fold-search nil)
        (nlre--last-buffer nil)
        (nlre--last-caps nil)
        (pattern "\\`\\(\\sw\\|\\s_\\)*\\'"))
    (cl-letf (((symbol-function 'nlre--syntax-run-plan-match)
               (lambda (&rest _) (error "entered the unbounded plan"))))
      (should (eq (nlre-string-match pattern "a_b" 0 3) 0))
      (should (equal (nlre-match-data t) '(0 3 2 3)))
      (should-not (nlre-string-match pattern "a_b" 0 2)))))

(ert-deftest nelisp-regexp-syntax-run-rejects-zero-group-numbers ()
  "Explicit group numbers must start with a nonzero digit, as in GNU."
  (let ((nlre--last-buffer nil)
        (nlre--last-caps nil))
    (dolist (pattern '("\\`\\(?0:\\sw\\|\\s_\\)*\\'"
                       "\\`\\(?01:\\sw\\|\\s_\\)*\\'"))
      (should (equal (should-error (nlre-string-match pattern "ab")
                                  :type 'invalid-regexp)
                     '(invalid-regexp "Invalid regular expression"))))))

(ert-deftest nelisp-regexp-syntax-run-capture-register-boundary ()
  "GNU records groups through 255 and ignores excess logical registers."
  (let ((case-fold-search nil)
        (nlre--last-buffer nil)
        (nlre--last-caps nil))
    (should (eq (nlre-string-match "\\`\\(?255:\\sw\\|\\s_\\)*\\'" "ab") 0))
    (should (eq (nlre-match-beginning 255) 1))
    (should (eq (nlre-match-end 255) 2))
    (dolist (group '(256 1000000))
      (let* ((pattern (format "\\`\\(?%d:\\sw\\|\\s_\\)*\\'" group))
             (compiled (nlre--compile-pattern pattern nil)))
        (should (= (aref compiled 1) 256))
        (should (eq (nlre-string-match pattern "ab") 0))
        (should-not (nlre-match-beginning group))
        (should (equal (nlre-match-data t) '(0 2)))))
    (should (eq (nlre-string-match "\\`\\(?256:a\\)\\(b\\)\\'" "ab") 0))
    (should (equal (nlre-match-data t) '(0 2)))))

(ert-deftest nelisp-regexp-syntax-run-rejects-group-number-overflow ()
  "Group numbers beyond GNU's signed int range fail before allocation."
  (dolist (number '("2147483648" "999999999999999999999999"))
    (let ((pattern (concat "\\`\\(?" number ":\\sw\\|\\s_\\)*\\'")))
      ;; Parse directly so the pre-fix negative control cannot attempt a
      ;; multi-billion-slot capture vector before reporting its acceptance.
      (should (equal (should-error (nlre--parse pattern)
                                  :type 'invalid-regexp)
                     '(invalid-regexp "Regular expression too big"))))))

(ert-deftest nelisp-regexp-syntax-run-failure-preserves-match-data ()
  "A failed run leaves the previous successful match data in place."
  (let ((case-fold-search nil)
        (nlre--last-buffer nil)
        (nlre--last-caps nil)
        (pattern "\\`\\(\\sw\\|\\s_\\)*\\'"))
    (should (eq (nlre-string-match pattern "a_b") 0))
    (should-not (nlre-string-match pattern "a b"))
    (should (equal (nlre-match-data t) '(0 3 2 3)))))

(provide 'nelisp-regexp-syntax-run-test)
