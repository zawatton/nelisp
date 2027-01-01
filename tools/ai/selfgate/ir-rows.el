;;; ir-rows.el --- public Ir rows for the lane self-gate  -*- lexical-binding: t; -*-
;; Rows compile their loops at run time.  The saved image has GNU's nil
;; default, which would turn every loop variable into a dynamic one.
(setq-default lexical-binding t)

;; Since r189 *scratch* starts in `lisp-interaction-mode', as in GNU.  Its
;; syntax table makes the same word and symbol searches cost up to 34 % less or
;; 27 % more (r188 in both modes), so the rows keep the mode of their baseline.
(when (eq major-mode 'lisp-interaction-mode) (fundamental-mode))

;; Each row is a function `selfgate-ROW' taking an iteration count N.
;; lane-selfgate.sh runs every row twice under callgrind, with N = 0 and
;; N = the row's count, and reports (Ir(N) - Ir(0)) / N as Ir per call.
;; The environment variables SELFGATE_ROW and SELFGATE_N select the row.
;; Rows must not depend on the user's files or configuration, or on the
;; environment: the file row uses the fixed system directory /usr, so its
;; cost does not change with TMPDIR.  The file row also binds its own
;; default-directory so the checkout path is never scanned for handlers.

;; intern-start and intern-cold-start count the entire process. The runner
;; takes this form directly as --eval so its ordinary startup runs without
;; loading this fixture or running an explicit dump reinit.
;; startup-eval: (progn (princ "IR-ROW-COMPLETE\n") (kill-emacs))

(defvar selfgate-sink nil)
(defvar selfgate-path "/usr/share/foo/bar.el")
(defvar selfgate-alist (let (r) (dotimes (i 300) (push (cons i i) r)) r))
(defvar selfgate-dir "/usr")

;; Only the rows with setup files use these helpers. Stable names under the
;; private measurement root remove PID-width-dependent setup paths while
;; preserving the normal make-temp-file behavior outside the shared runner.
(when (member (getenv "SELFGATE_ROW")
              '("ftr" "eth" "etn" "fth" "fta" "ld1" "ld400"
                "eld" "drd" "dired-first-change-500"))
  (defun selfgate-fixture-path (kind name fallback-prefix &optional suffix)
    (let ((root (getenv "SELFGATE_FIXTURE_ROOT")))
      (if root
          (let ((path (expand-file-name (concat name (or suffix "")) root)))
            (if (eq kind 'directory)
                (progn
                  (make-directory path)
                  (set-file-modes path #o700))
              (progn
                (write-region "" nil path nil 'silent)
                (set-file-modes path #o600)))
            path)
        (make-temp-file fallback-prefix (eq kind 'directory) suffix)))))

(defun selfgate-vp (n)
  "vectorp on a vector."
  (let ((v (vector 1 2)) r) (dotimes (_ n) (setq r (vectorp v))) (setq selfgate-sink r)))

(defun selfgate-hp (n)
  "hash-table-p on a hash table."
  (let ((h (make-hash-table)) r) (dotimes (_ n) (setq r (hash-table-p h))) (setq selfgate-sink r)))

(defun selfgate-eh (n)
  "Put and get fresh equal cons keys in a bounded-size table."
  (let ((h (make-hash-table :test 'equal :size 256)) (ok t))
    (dotimes (i n)
      (let* ((k (logand i 255))
             (key (cons k (* k 2))))
        (puthash key k h)
        (unless (eql (gethash (cons k (* k 2)) h) k)
          (setq ok nil))))
    (setq selfgate-sink ok)
    (princ "IR-ROW-COMPLETE\n")))

(defun selfgate-sm (n)
  "Literal string-match on a short string."
  (dotimes (_ n) (setq selfgate-sink (string-match "bar" selfgate-path))))

(defun selfgate-string-match-workload (n regexp string expected registers)
  "Measure warm matches through a byte-compiled caller."
  (let ((case-fold-search t)
        (step (byte-compile '(lambda (pattern subject)
                              (string-match pattern subject)))))
    (unless (and (eql (funcall step regexp string) expected)
                 (equal (match-data t) registers))
      (error "Unexpected string-match warm-up result"))
    (dotimes (_ n)
      (setq selfgate-sink (funcall step regexp string)))
    (when (> n 0)
      (unless (and (eql selfgate-sink expected)
                   (equal (match-data t) registers))
        (error "Unexpected string-match result")))))

(defun selfgate-smf (n)
  "Match a cached filename suffix."
  (selfgate-string-match-workload n "\\.elc\\'" "foo.elc" 3 '(3 7)))

(defun selfgate-smg (n)
  "Match a cached filename pattern with two capture groups."
  (selfgate-string-match-workload
   n "\\`[a-z]+-\\([0-9]+\\)\\.\\(el\\|elc\\)\\'"
   "foo-12.elc" 0 '(0 10 4 6 7 10)))

(defun selfgate-spp (n)
  "Case-sensitive prefix check on short strings."
  (dotimes (_ n) (setq selfgate-sink (string-prefix-p "foo" "foobar"))))

(defun selfgate-cmps (n)
  "Compare short strings with case folding, including a multibyte character."
  (dotimes (_ n)
    (setq selfgate-sink (compare-strings "FÖO" 0 nil "fööbar" 0 3 t))))

(defun selfgate-mapc (n)
  "mapc #'car over a 300-element alist."
  (dotimes (_ n) (setq selfgate-sink (mapc #'car selfgate-alist))))

(defun selfgate-la (n)
  "search-backward for an Org heading over a 400 KB buffer."
  (with-temp-buffer
    (insert (make-string 400000 ?a) "\n* h\n")
    (goto-char (point-max))
    (dotimes (_ n)
      (setq selfgate-sink (search-backward "\n* " nil t))
      (goto-char (point-max)))))

(defun selfgate-fa (n)
  "file-attributes of an existing directory."
  (let ((default-directory "/usr/"))
    (dotimes (_ n) (setq selfgate-sink (file-attributes selfgate-dir)))))

(defun selfgate-dv (n)
  "define-key with a vector key into a sparse keymap."
  (let ((m (make-sparse-keymap)) (k (kbd "C-c a")))
    (dotimes (_ n) (define-key m k 'ignore))))

;; Gate-hole rows (mechanism 4, 2026-12-06): regressions that were found
;; outside the gate.  special-let was +46% against the 2026-10-25 build, and
;; evaluation of pre-read forms went from 1.61 to 1.86 s, with no row
;; catching either.

(defvar selfgate-special 0)

(defun selfgate-sl (n)
  "let of a special variable, read inside the body."
  (dotimes (i n)
    (let ((selfgate-special i))
      (setq selfgate-sink selfgate-special))))

(defvar selfgate-forms
  (car (read-from-string
        "((defvar selfgate-pe-v 1)
          (defun selfgate-pe-f (x) (if (> x 0) (* x 2) (- x)))
          (let ((a 1) (b 2)) (setq selfgate-sink (+ a b)))
          (when (selfgate-pe-f 3) (setq selfgate-sink (list 1 2 3)))
          (dolist (y '(1 2 3)) (setq selfgate-sink y))
          (condition-case nil (car 1) (error nil))
          (let* ((s \"abc\") (n (length s))) (setq selfgate-sink (concat s (number-to-string n))))
          (setq selfgate-sink (mapcar (lambda (z) (1+ z)) '(1 2 3)))
          (cond ((eq selfgate-sink 'x) 1) (t 2))
          (unless nil (setq selfgate-sink (assq 'b '((a . 1) (b . 2))))))"))
  "Pre-read top-level forms: plain eval of forms already read, as a source
load evaluates them.")

(defun selfgate-pe (n)
  "eval each pre-read form, lexically, N times."
  (dotimes (_ n)
    (dolist (f selfgate-forms) (eval f t))))

(defun fxc-undef2 (x) (fxc-nothere2 x))
(defun fxc-nothere2 (x) (+ x 1))

(defun selfgate-native-fx (n)
  "Call a prepared FX closure from the baked fxc-undef2 native row."
  (nelisp--fx-register 'fxc-undef2)
  (unless (nelisp-nc-select 'fxc-undef2 'native)
    (error "Missing fxc-undef2 native row"))
  (nelisp--fx-register 'fxc-nothere2)
  (dotimes (_ 8) (fxc-undef2 7))
  (dotimes (_ n) (setq selfgate-sink (fxc-undef2 7))))
;; Face-heavy package load (gate hole found 2026-12-06: face-mutator advice
;; added 0.68% Ir to a ddskk source load and no row saw it).
(defvar selfgate-face-counter 0)
(defun selfgate-df (n)
  "Define a fresh face and set two attributes on it, N times."
  (dotimes (_ n)
    (let ((f (intern (format "selfgate-face-%d" (setq selfgate-face-counter (1+ selfgate-face-counter))))))
      (custom-declare-face f '((t :weight bold)) "Self-gate face." :group 'faces)
      (set-face-attribute f nil :foreground "red")
      (set-face-attribute f nil :underline t))))
(defun selfgate-syntax-buffer (count)
  "Populate the current Emacs Lisp buffer with COUNT generated defuns."
  (dotimes (i count)
    (insert (format "(defun selfgate-f%03d (x)\n  ;; Sample comment.\n  (if x (list x \"text\") nil))\n" i)))
  (emacs-lisp-mode))

(defun selfgate-bs (n)
  "Move backward one sexp from the end of a 100-defun buffer."
  (with-temp-buffer
    (selfgate-syntax-buffer 100)
    (let ((parse-sexp-lookup-properties t))
      (dotimes (_ n)
        (goto-char (point-max))
        (backward-sexp)))))

(defun selfgate-pp (n)
  "Parse a generated 8 KB Emacs Lisp buffer."
  (with-temp-buffer
    (selfgate-syntax-buffer 108)
    (dotimes (_ n)
      (setq selfgate-sink (parse-partial-sexp (point-min) (point-max))))))

(when (member (getenv "SELFGATE_ROW") '("indreg" "indreg2x"))
  (defun selfgate--indreg (n lines expected)
    "Reindent the first LINES of GNU subr.el N times and check EXPECTED MD5."
    (let* ((fixture
            (with-temp-buffer
              (insert-file-contents "vendor/emacs-lisp/subr.el")
              (goto-char (point-min))
              (forward-line lines)
              (cons (replace-regexp-in-string
                     "^[ \t]+" "" (buffer-substring-no-properties (point-min) (point)))
                    ;; Keep the backing buffer, as in the everyday-ops indent row.
                    (buffer-substring-no-properties (point) (point-max)))))
           (end (1+ (length (car fixture))))
           (inhibit-message t))
      (dotimes (_ n)
        (with-temp-buffer
          (insert (car fixture) (cdr fixture))
          (emacs-lisp-mode)
          (narrow-to-region (point-min) end)
          (indent-region (point-min) (point-max))
          ;; Check the edited text against GNU Emacs 31.1.
          (unless (equal (md5 (current-buffer)) expected)
            (error "Unexpected reindentation of subr.el"))))
      (princ "IR-ROW-COMPLETE\n")))

  (defun selfgate-indreg (n)
    (selfgate--indreg n 400 "6d56a8e954a6c3ad9a353b5cbd18cc19"))

  (defun selfgate-indreg2x (n)
    (selfgate--indreg n 800 "37a316ebeedf37fb00147be1b3917dfc")))

;; synscen4 inputs generated by GNU 31.1 with SYN4_GENERATE=1; the
;; expected hashes cover the widened backing buffer, including its non-ASCII tail.
(when (member (getenv "SELFGATE_ROW") '("unc3k" "ind3k"))
  (defun selfgate--syn3k (n row expected original)
    (require 'newcomment)
    (with-temp-buffer
      (insert-file-contents (concat "bench/census/synscen4-" row ".input"))
      (emacs-lisp-mode)
      (goto-char 1)
      (forward-line 3000)
      (let ((end (point)) (inhibit-message t) (start (float-time)))
        (unless (equal row "uc") (narrow-to-region 1 end))
        (dotimes (_ n)
          (if (equal row "uc") (uncomment-region 1 end)
            (indent-region 1 (point-max))))
        (princ (format "SYN3K-TIME %.9f\n" (- (float-time) start))))
      (widen)
      (unless (equal (md5 (current-buffer)) (if (> n 0) expected original))
        (error "synscen4 GNU output hash mismatch")))
    (princ "IR-ROW-COMPLETE\n"))
  (defun selfgate-unc3k (n)
    (selfgate--syn3k n "uc" "09c534f6fc32f51b300f97146292111e"
                     "60e3e30e7e47a515acb424e8de4715ea"))
  (defun selfgate-ind3k (n)
    (selfgate--syn3k n "in" "8d98e321aed8c20bfcba86c23da35e7e"
                     "33309b87414acef50fac25029e3bc3e7")))

(defconst selfgate-pps-line
  "(defun syntax-sample (x) (list \"sample text\" (1+ (min x 9)))) ; trailing sample comment...\n")

(defun selfgate-pps-buffer ()
  (emacs-lisp-mode)
  (dotimes (_ 300) (insert selfgate-pps-line)))

(defun selfgate-pps (n)
  "Check the depth after parsing a 27 KB Emacs Lisp fixture."
  (with-temp-buffer
    (selfgate-pps-buffer)
    (let ((step (byte-compile
                 '(lambda ()
                    (nth 0 (parse-partial-sexp 1 (point-max)))))))
      (unless (eql (funcall step) 0)
        (error "Unexpected parse-partial-sexp warm-up depth"))
      (dotimes (_ n)
        (unless (eql (funcall step) 0)
          (error "Unexpected parse-partial-sexp depth"))))))

(defun selfgate-ppc (n)
  "Check successive syntax-ppss states at 20 positions in the fixture."
  (with-temp-buffer
    (selfgate-pps-buffer)
    (let ((positions nil)
          (step (byte-compile
                 '(lambda (positions)
                    (dolist (position positions)
                      (unless (eql (car (syntax-ppss position)) 0)
                        (error "Unexpected syntax-ppss depth")))))))
      (dotimes (i 20)
        (push (+ (point-min) (* (1+ i) 15 (length selfgate-pps-line)))
              positions))
      (setq positions (nreverse positions))
      (funcall step positions)
      (dotimes (_ n)
        (syntax-ppss-flush-cache (point-min))
        (funcall step positions)))))

(defun selfgate-fs (n)
  "Walk a generated 8 KB Emacs Lisp buffer one forward sexp at a time."
  (with-temp-buffer
    (selfgate-syntax-buffer 108)
    (dotimes (_ n)
      (goto-char (point-min))
      (dotimes (_ 108) (forward-sexp)))))

(defun selfgate-fsx (n)
  "Move forward over 300 Emacs Lisp definitions and check the endpoint."
  (with-temp-buffer
    (emacs-lisp-mode)
    (let ((definition
           "(defun foo (x) \"doc string\" (let ((y x)) ;; comment\n  (if y (message \"%s\" y) nil)))\n"))
      (dotimes (_ 300) (insert definition)))
    (let ((expected (1- (point-max)))
          (step (byte-compile
                 '(lambda ()
                    (goto-char (point-min))
                    (dotimes (_ 300) (forward-sexp))
                    (point)))))
      (unless (= (funcall step) expected)
        (error "Unexpected forward-sexp warm-up endpoint"))
      (dotimes (_ n)
        (unless (= (funcall step) expected)
          (error "Unexpected forward-sexp endpoint"))))))

;; Handlers in byte-code loops: both loops must push and pop them without leaving.
(defun selfgate-hcc (n)
  "Run a condition-case whose body returns N times 1000."
  (let (r) (dotimes (i (* 1000 n)) (setq r (condition-case nil (1+ i) (error 0)))) (setq selfgate-sink r))
  (princ "IR-ROW-COMPLETE\n"))
(defun selfgate-hct (n)
  "Throw to a catch in the same function N times 1000."
  (let (r) (dotimes (i (* 1000 n)) (setq r (catch 'selfgate (throw 'selfgate i)))) (setq selfgate-sink r))
  (princ "IR-ROW-COMPLETE\n"))
(defun selfgate-huw (n)
  "Run an unwind-protect N times 1000."
  (let ((r 0)) (dotimes (i (* 1000 n)) (unwind-protect (setq selfgate-sink i) (setq r (1+ r)))) (setq selfgate-sink r))
  (princ "IR-ROW-COMPLETE\n"))
(defun selfgate-qfn (n)
  "Write nil to quit-flag N times 1000."
  (dotimes (_ (* 1000 n)) (setq quit-flag nil))
  (princ "IR-ROW-COMPLETE\n"))

;; The primitives Org's font-lock calls most, through a byte-code call each.
(defvar selfgate-fp-list '(("a" . 1) ("b" . 2) ("c" . 3)))
(defvar selfgate-fp-marker nil)
(defun selfgate-mbe (n)
  "Read both ends of two groups N times 1000."
  (with-temp-buffer
    (insert "alpha beta gamma")
    (goto-char 1)
    (looking-at "\\(a[a-z]*\\) \\(b\\)")
    (let ((s 0))
      (dotimes (_ (* 1000 n))
        (setq s (+ (match-beginning 0) (match-end 1) (match-beginning 2) (match-end 2))))
      (setq selfgate-sink s)))
  (princ "IR-ROW-COMPLETE\n"))
(defun selfgate-stm (n)
  "Move a marker within its buffer N times 1000."
  (with-temp-buffer
    (insert "alpha beta gamma")
    (setq selfgate-fp-marker (make-marker))
    (set-marker selfgate-fp-marker 1)
    (dotimes (i (* 1000 n)) (set-marker selfgate-fp-marker (if (= 0 (% i 2)) 3 5)))
    (setq selfgate-sink (marker-position selfgate-fp-marker))
    (set-marker selfgate-fp-marker nil))
  (princ "IR-ROW-COMPLETE\n"))
(defun selfgate-aso (n)
  "Find the last of three string keys N times 1000."
  (let (r)
    (dotimes (_ (* 1000 n)) (setq r (assoc "c" selfgate-fp-list)))
    (setq selfgate-sink r))
  (princ "IR-ROW-COMPLETE\n"))
(defun selfgate-cps (n)
  "Copy a list of three N times 1000."
  (let (r)
    (dotimes (_ (* 1000 n)) (setq r (copy-sequence selfgate-fp-list)))
    (setq selfgate-sink r))
  (princ "IR-ROW-COMPLETE\n"))
(defun selfgate-ubm (n)
  "Leave a binding, an excursion and an inner binding with one unbind, N times 1000."
  (with-temp-buffer
    (insert "alpha beta gamma")
    (dotimes (i (* 1000 n))
      (let ((selfgate-fp-marker i))
        (save-excursion
          (goto-char 3)
          (let ((selfgate-fp-list selfgate-fp-marker))
            (setq selfgate-sink selfgate-fp-list))))))
  (princ "IR-ROW-COMPLETE\n"))
(defun selfgate-syw (n)
  "Parse 6000 characters of Japanese text N times with a fresh state."
  (with-temp-buffer
    (dotimes (i 300)
      (insert "設備点検の結果を確認した。(報告書)\n"))
    (dotimes (_ n)
      (setq selfgate-sink (parse-partial-sexp (point-min) (point-max)))))
  (princ "IR-ROW-COMPLETE\n"))

(defun selfgate-fl (n)
  "Fontify a generated 8 KB Emacs Lisp buffer from scratch."
  (with-temp-buffer
    (dotimes (i 8)
      (insert (format "(defun selfgate-fontify-%d (x)\n  ;; Sample comment.\n  (list \"text\"\n" i))
      (dotimes (_ 53)
        (insert "   (1+ (min x 9))\n"))
      (insert "   ))\n"))
    (emacs-lisp-mode)
    (dotimes (_ n)
      (setq font-lock-fontified nil)
      (syntax-ppss-flush-cache (point-min))
      (font-lock-ensure))))

(let ((row (getenv "SELFGATE_ROW")))
  (when (and row (>= (length row) 4)
             (member (substring row 0 4) '("jp1-" "jb1-" "js1-" "ji1-")))
    (load (expand-file-name "ir-json1-rows.el" (file-name-directory load-file-name))
          nil t t)))

(defun selfgate-jp (n)
  "Parse a JSON array of 2,000 small objects."
  (let ((text (concat "[" (mapconcat #'identity
                                    (make-list 2000 "{\"id\":42,\"name\":\"a small object\"}")
                                    ",") "]")))
    (dotimes (_ n)
      (setq selfgate-sink (json-parse-string text)))))

(defun selfgate-js (n)
  "Serialize a vector of 2,000 two-key alists."
  (let ((objects (vconcat
                  (mapcar (lambda (i) (list (cons 'id i)
                                           (cons 'name "a small object")))
                          (number-sequence 1 2000)))))
    (dotimes (_ n)
      (setq selfgate-sink (json-serialize objects)))))

(defun selfgate-sk (n)
  "Load the six generated Japanese UTF-8 sources N times (source-load row).
The fixture comes from gen-sk-fixture.py; lane-selfgate.sh generates it and
names its directory in SELFGATE_SKDIR.  It stands in for loading an input
method package from source: coding cookie detection, multibyte reading,
defcustom and defun evaluation."
  (let ((dir (getenv "SELFGATE_SKDIR")))
    (dotimes (_ n)
      (dotimes (i 6)
        (load (expand-file-name (format "sgsk%d.el" i) dir) nil t t)))))

(defun selfgate-skd (n)
  "Load the six generated sources N times with lexical-binding nil (row skd).
SELFGATE_SKDDIR holds the row sk fixture with its cookie switched to nil, so
the first load takes the dynamic-mode defcustom path that row sk does not."
  (let ((dir (getenv "SELFGATE_SKDDIR")))
    (dotimes (_ n)
      (dotimes (i 6)
        (load (expand-file-name (format "sgsk%d.el" i) dir) nil t t)))))

(defun selfgate-cs (n)
  "Look up the syntax of an ASCII letter."
  (dotimes (_ n)
    (setq selfgate-sink (char-syntax ?a)))
  (when (> n 0)
    (unless (eq selfgate-sink ?w) (error "Unexpected char-syntax"))))

(defun selfgate-fw (n)
  "Move forward one word from the beginning of a short buffer."
  (with-temp-buffer
    (insert "hello world foo bar baz ")
    (dotimes (_ n)
      (goto-char (point-min))
      (setq selfgate-sink (forward-word 1)))
    (when (> n 0)
      (unless (and selfgate-sink (= (point) 6)) (error "Unexpected forward-word")))))

(defun selfgate-bw (n)
  "Move backward one word from the end of a short buffer."
  (with-temp-buffer
    (insert "hello world foo bar baz ")
    (dotimes (_ n)
      (goto-char (point-max))
      (setq selfgate-sink (backward-word 1)))
    (when (> n 0)
      (unless (and selfgate-sink (= (point) 21)) (error "Unexpected backward-word")))))

(defun selfgate-cap (n)
  "Capitalize a short string both with and without lowercasing its interiors."
  (let (capitalized initials)
    (dotimes (_ n)
      (setq capitalized (capitalize "hello world foo bar")
            initials (upcase-initials "hello world foo bar")))
    (when (> n 0)
      (unless (and (equal capitalized "Hello World Foo Bar")
                   (equal initials "Hello World Foo Bar"))
        (error "Unexpected capitalization")))))
(defun selfgate-wtb (n)
  "Create, use, and kill a temporary buffer."
  (dotimes (_ n)
    (setq selfgate-sink
          (with-temp-buffer (insert "x") (buffer-size)))))

(defun selfgate-blv (n)
  "Read a buffer-local value from another buffer."
  (with-temp-buffer
    (setq-local fill-column 70)
    (let ((buffer (current-buffer)))
      (with-temp-buffer
        (dotimes (_ n)
          (setq selfgate-sink (buffer-local-value 'fill-column buffer)))))))

(defun selfgate-dfv (n)
  "Read the default of a buffer-local variable."
  (dotimes (_ n)
    (setq selfgate-sink (default-value 'fill-column))))

(defun selfgate-wlp (n)
  "Check the selected window's liveness."
  (dotimes (_ n)
    (setq selfgate-sink (window-live-p (selected-window)))))

(defun selfgate-to (n)
  "Read the type of an ordinary record."
  (let ((object (record 'selfgate-record 1)))
    (dotimes (_ n)
      (setq selfgate-sink (type-of object)))))

(defun selfgate-csv (n)
  "Set fill-column through Customize N times after one warm-up call."
  (customize-set-variable 'fill-column 70)
  (dotimes (_ n)
    (customize-set-variable 'fill-column 70))
  (unless (= (default-value 'fill-column) 70)
    (error "Customize did not set the default fill-column")))

(defun selfgate-gcp (n)
  "Look up the general category of an ASCII lowercase letter."
  (unless (eq (get-char-code-property ?a 'general-category) 'Ll)
    (error "Unexpected general category"))
  (dotimes (i n)
    (setq selfgate-sink (get-char-code-property (+ ?a (% i 26)) 'general-category)))
  (when (> n 0)
    (unless (eq selfgate-sink 'Ll) (error "Unexpected general category"))))

(defun selfgate-cup (n)
  "Test the Unicode case of an ASCII uppercase letter."
  (unless (char-uppercase-p ?A) (error "Unexpected uppercase predicate"))
  (dotimes (i n)
    (setq selfgate-sink (char-uppercase-p (+ ?A (% i 26)))))
  (when (> n 0)
    (unless selfgate-sink (error "Unexpected uppercase predicate"))))

(defun selfgate-ucj (n)
  "Uppercase a fullwidth Latin character."
  (dotimes (i n)
    (setq selfgate-sink (upcase (+ ?ａ (% i 26)))))
  (when (> n 0)
    (unless (= selfgate-sink (+ ?Ａ (% (1- n) 26)))
      (error "Unexpected fullwidth uppercase character"))))

(defun selfgate-pbs (n)
  "Print a small mixed list to an erased buffer N times."
  (with-temp-buffer
    (let ((buffer (current-buffer))
          (object '(a b 1 "s" (c . d))))
      (dotimes (_ n)
        (erase-buffer)
        (setq selfgate-sink (prin1 object buffer))))))

(defun selfgate-pbb (n)
  "Print a 500-element nested list to an erased buffer N times."
  (with-temp-buffer
    (let ((buffer (current-buffer))
          (object (make-list 500 '(a b 1 "s" (c . d)))))
      (dotimes (_ n)
        (erase-buffer)
        (setq selfgate-sink (prin1 object buffer))))))

(defun selfgate-list-workload (n work input)
  "Run a byte-compiled WORK with INPUT, N times."
  (require 'bytecomp)
  (let ((run (byte-compile work)))
    (dotimes (_ n)
      (setq selfgate-sink (funcall run input)))))

(defun selfgate-rd (n)
  "Remove equal duplicates from 3,000 strings."
  (require 'cl-lib)
  (selfgate-list-workload
   n '(lambda (input) (cl-remove-duplicates input :test #'equal))
   (let (input)
     (dotimes (i 3000 input)
       (push (format "selfgate-%04d" (% i 2900)) input)))))

(defun selfgate-ri (n)
  "Remove odd elements from a 100,000-element list."
  (require 'cl-lib)
  (selfgate-list-workload
   n '(lambda (input) (cl-remove-if #'cl-oddp input))
   (number-sequence 0 99999)))

(defun selfgate-sf (n)
  "Filter a 100,000-element list for odd elements."
  (require 'cl-lib)
  (require 'seq)
  (selfgate-list-workload
   n '(lambda (input) (seq-filter #'cl-oddp input))
   (number-sequence 0 99999)))

(defun selfgate-mc (n)
  "Map 1+ over 100,000 elements and reverse the resulting list."
  (selfgate-list-workload
   n '(lambda (input) (nreverse (mapcar #'1+ input)))
   (number-sequence 0 99999)))

(defun selfgate-ac (n)
  "Call the symbol alias for the Lisp buffer-size provider from bytecode."
  (let ((loop (byte-compile
               '(lambda (count)
                  (while (> count 0)
                    (setq selfgate-sink (buffer-size) count (1- count)))))))
    (funcall loop 2)
    (funcall loop n)))

(defun selfgate-ap (n)
  "Spread a run-time argument list to the variadic addition subr."
  (let ((loop (byte-compile
               '(lambda (count)
                  (while (> count 0)
                    (setq selfgate-sink
                          (apply selfgate-apply-function selfgate-apply-arguments)
                          count (1- count)))))))
    (funcall loop 2)
    (funcall loop n)))

(defun selfgate-cb (n)
  "Read the current buffer through the bytecode opcode."
  (let ((loop (byte-compile
               '(lambda (count)
                  (while (> count 0)
                    (setq selfgate-sink (current-buffer) count (1- count)))))))
    (funcall loop 2)
    (funcall loop n)))

(defun selfgate-fx (n)
  "Call a prepared function between writes to a separate FX countdown."
  (eval '(defun selfgate-fx-callee (arg) (identity arg)) t)
  (nelisp--fx-register 'selfgate-fx-callee)
  (let ((loop (byte-compile
               '(lambda (count)
                  (while (> count 0)
                    (puthash selfgate-fx-countdown-key 63 nelisp--fx-table)
                    (setq selfgate-sink (selfgate-fx-callee count)
                          count (1- count)))))))
    (funcall loop 2)
    (funcall loop n)))

(defun selfgate-sps (n)
  "Take a short slice of a 3,000-character string with 30 face runs."
  (let ((string (make-string 3000 ?x)))
    (dotimes (i 30)
      (put-text-property (* i 100) (+ (* i 100) 60) 'face 'bold string))
    (let ((step (byte-compile (lambda (source) (substring source 15 25)))))
      (dotimes (_ n)
        (setq selfgate-sink (funcall step string))))))

(defun selfgate-spsb (n)
  "Take a short slice of a 3,000-character string with 30 face runs.
The string is a full copy: the copy's interval tree is built balanced, so the row does
not depend on the pseudo-random tree shape that single insertions give (row `sps' moved
in steps of 1,000 Ir with it, on one and the same build)."
  (let ((string (make-string 3000 ?x)))
    (dotimes (i 30)
      (put-text-property (* i 100) (+ (* i 100) 60) 'face 'bold string))
    (setq string (substring string 0 3000))
    (let ((step (byte-compile (lambda (source) (substring source 15 25)))))
      (dotimes (_ n)
        (setq selfgate-sink (funcall step string))))))

(defun selfgate--fontlock-fresh (mode text n)
  "Fontify N fresh buffers holding TEXT in major MODE."
  (require 'font-lock)
  (dotimes (_ n)
    (with-temp-buffer
      (insert text)
      (funcall mode)
      (font-lock-mode 1)
      (font-lock-ensure)
      (setq selfgate-sink (get-text-property (/ (point-max) 2) 'face)))))

(defun selfgate-flel (n)
  "Fontify a fresh buffer of 100 Emacs Lisp functions (24 kB, no syntax-table property).
The cost of a search must not grow with the buffer: before the syntax-key memo this
took 15,012M instructions, after it 1,798M, and twice the text took four times as much."
  (let ((text (mapconcat
               (lambda (i)
                 (format ";; comment %d\n(defun fl-fn%d (a b &optional c) \"Docstring %d with `quoted'.\"\n  (let ((x (if c (+ a b) 'sym)) (s \"string literal\"))\n    (cond ((eq a 1) (message \"%%s\" x)) (t (setq b :keyword)))\n    (when (string= s \"z\") (setq x nil))\n    x))\n\n" i i i))
               (number-sequence 0 99) "")))
    (selfgate--fontlock-fresh #'emacs-lisp-mode text n)))

(defun selfgate-flpy (n)
  "Fontify a fresh buffer of 100 Python functions, whose strings carry syntax-table properties."
  (require 'python)
  (let ((text (mapconcat
               (lambda (i)
                 (format "def f%d(a, b=1):\n    \"\"\"Doc %d with 'quotes'.\n\n    More text.\n    \"\"\"\n    x = [a, b, \"str\", 'c']\n    if a:\n        return x\n    return None\n\n" i i))
               (number-sequence 0 99) "")))
    (selfgate--fontlock-fresh #'python-mode text n)))

(defun selfgate-aca (n)
  "Apply ANSI colors to one 600-line string."
  (require 'ansi-color)
  (let ((string (apply #'concat (make-list 600 "\e[31mred\e[0m plain\n")))
        (step (byte-compile (lambda (source) (ansi-color-apply source)))))
    (dotimes (_ n)
      (let ((ansi-color-context nil))
        (setq selfgate-sink (funcall step string))))))

(defun selfgate-apr (n)
  "Find the Tramp compatibility functions once per iteration."
  (require 'tramp)
  (let ((step (byte-compile
               (lambda () (apropos-internal "\\`tramp-compat-" #'functionp)))))
    (dotimes (_ n)
      (setq selfgate-sink (funcall step)))))

(defun selfgate-fne (n)
  "Read the final extension of a multi-dot absolute file name."
  (dotimes (_ n)
    (setq selfgate-sink (file-name-extension "/a/b/foo.tar.gz"))))

(defvar selfgate-apply-function (symbol-function '+))

(defvar selfgate-apply-arguments '(1 2))

(defvar nelisp--fx-table)

(defvar selfgate-fx-countdown-key (list 'selfgate-fx-countdown))

(defconst selfgate-class-slots
  '((a :initarg :a :initform 1)
    (b :initarg :b :initform 2)
    (c :initarg :c :initform 3)
    (d :initarg :d :initform 4)
    (e :initarg :e :initform 5)
    (f :initarg :f :initform 6)
    (g :initarg :g :initform 7)
    (h :initarg :h :initform 8)))

(defun selfgate-dcl (n)
  "Execute a byte-compiled eight-slot defclass N times."
  (require 'eieio)
  (require 'bytecomp)
  (let ((define (byte-compile
                 `(lambda () (defclass selfgate-dcl-class ()
                               ,selfgate-class-slots)))))
    (dotimes (_ n) (funcall define)))
  (when (> n 0)
    (unless (= (length (eieio-class-slots 'selfgate-dcl-class)) 8)
      (error "Unexpected byte-compiled class slots"))))

(defun selfgate-dcl-eval (n)
  "Eval a pre-read eight-slot defclass N times, including macro expansion."
  (require 'eieio)
  (let ((form `(defclass selfgate-dcl-eval-class () ,selfgate-class-slots)))
    (dotimes (_ n) (eval form t)))
  (when (> n 0)
    (unless (= (length (eieio-class-slots 'selfgate-dcl-eval-class)) 8)
      (error "Unexpected interpreted class slots"))))

(defconst selfgate-dcl-fixture
  (expand-file-name "dcl-fixture.el" (file-name-directory load-file-name)))

(defun selfgate-dcl-elc-prepare (directory)
  "Compile the class fixture in DIRECTORY and return its absolute .elc name."
  (require 'eieio)
  (require 'bytecomp)
  (let* ((source (expand-file-name "dcl-fixture.el" directory))
         (compiled (concat source "c")))
    (copy-file selfgate-dcl-fixture source)
    (unless (and (byte-compile-file source) (file-readable-p compiled))
      (error "Couldn't compile the class fixture"))
    compiled))

(defun selfgate-dcl-elc (n)
  "Load the byte-compiled ten-class fixture N times."
  (let ((directory (make-temp-file "selfgate-dcl-" t)))
    (unwind-protect
        (let ((compiled (selfgate-dcl-elc-prepare directory)))
          (dotimes (_ n) (load compiled nil t t))
          (when (> n 0)
            (let ((object (make-instance 'selfgate-dcl-fixture-prefix)))
              (unless (and (equal (symbol-file 'selfgate-dcl-fixture-prefix
                                               'define-type)
                                  compiled)
                           (equal (slot-value object 'command-label) "command")
                           (eq (slot-value object 'prefix-state) 'prefix))
                (error "Unexpected class fixture after compiled load")))))
      (delete-directory directory t))))

(defun selfgate-completion-table ()
  "Generate a 5,000-element list with prefix hits, flex-only hits and misses."
  (let (table)
    (dotimes (i 5000 (nreverse table))
      (push (format "%s%04d"
                    (aref ["foo-alpha-bar-" "foo-beta-qux-"
                           "foo-alpine-bureau-" "quux-"] (% i 4))
                    i)
            table))))

(defun selfgate-cpt (n)
  "Find the common prefix in a 5,000-element completion list."
  (let ((table (selfgate-completion-table)))
    (dotimes (_ n)
      (setq selfgate-sink (try-completion "foo-al" table)))))

(defun selfgate-cpl (n)
  "Return all prefix matches from a 5,000-element completion list."
  (let ((table (selfgate-completion-table)))
    (dotimes (_ n)
      (setq selfgate-sink (all-completions "foo-al" table)))))

(defun selfgate-cob (n)
  "Complete against a 5,000-symbol private obarray in both case settings."
  (let ((table (obarray-make)))
    (dotimes (i 5000)
      (intern (concat "sym-" (number-to-string i)) table))
    (dotimes (_ n)
      (setq selfgate-sink
            (cons (let ((completion-ignore-case nil))
                    (length (all-completions "sym-1" table)))
                  (let ((completion-ignore-case t))
                    (length (all-completions "sym-1" table))))))))

(defun selfgate-multibyte-search (n lines line regexp matches-per-line)
  "Search a fixed multibyte buffer N times through a byte-compiled step."
  (let ((case-fold-search t)
        (step (byte-compile
               '(lambda (pattern)
                  (goto-char 1)
                  (let ((matches 0))
                    (while (re-search-forward pattern nil t)
                      (setq matches (1+ matches)))
                    matches)))))
    (with-temp-buffer
      (set-buffer-multibyte t)
      (dotimes (_ lines) (insert line "\n"))
      ;; Warm the regexp before either trip count.
      (goto-char 1)
      (unless (re-search-forward regexp nil t)
        (error "Unexpected multibyte search warm-up result"))
      (dotimes (_ n)
        (setq selfgate-sink (funcall step regexp)))
      (when (> n 0)
        (unless (= selfgate-sink (* lines matches-per-line))
          (error "Unexpected multibyte match count: %S" selfgate-sink))))))

(defun selfgate-rmj (n)
  "Search for hiragana runs in 200 lines of Japanese text."
  (selfgate-multibyte-search
   n 200 "吾輩は猫である。名前はまだ無い。どこで生れたかとんと見当がつかぬ。"
   "[ぁ-ん]+" 7))

(defun selfgate-rmj4 (n)
  "Search for hiragana runs in 800 lines of Japanese text."
  (selfgate-multibyte-search
   n 800 "吾輩は猫である。名前はまだ無い。どこで生れたかとんと見当がつかぬ。"
   "[ぁ-ん]+" 7))

(defun selfgate-rcj (n)
  "Search for a Japanese-category run followed by 日本語."
  (selfgate-multibyte-search n 32 "あいう日本語 abc 日本語。" "\\cj+日本語" 1))

(defun selfgate-face-workload (n work)
  "Run byte-compiled face WORK N times, checking its weight result."
  (require 'bytecomp)
  (let ((step (byte-compile work)))
    (unless (and (byte-code-function-p step) (eq (funcall step) 'bold))
      (error "Face benchmark did not return bold from bytecode"))
    (dotimes (_ n)
      (setq selfgate-sink (funcall step)))))

(defun selfgate-sfa (n)
  "Set and read attributes of a face."
  (selfgate-face-workload
   n '(lambda ()
        (make-face 'p8-face)
        (set-face-attribute 'p8-face nil
                            :foreground "red" :weight 'bold :slant 'italic)
        (face-attribute 'p8-face :weight))))

(defun selfgate-fss (n)
  "Set a face spec and read the resulting face weight."
  (selfgate-face-workload
   n '(lambda ()
        (face-spec-set 'p8-face2 '((t (:foreground "blue" :weight bold))))
        (face-attribute 'p8-face2 :weight nil t))))

(defun selfgate-fxw (n)
  "Make the first 64 calls to each of three dump-resident functions."
  (dolist (name '(cl-delete help-function-arglist rx--generate-alt))
    (unless (and (fboundp name) (not (autoloadp (symbol-function name))))
      (error "Missing dump function %S" name)))
  (dotimes (_ n)
    (dotimes (_ 64)
      (setq selfgate-sink (cl-delete 'b (list 'a 'b 'c)))
      (setq selfgate-sink (help-function-arglist '(lambda (x &optional y) x)))
      (setq selfgate-sink (rx--generate-alt nil '((97 . 99)) nil)))))

(defun selfgate-fxi (n)
  "Make 64 calls to each of 20 dump-resident functions seen compiling at init."
  (let ((menu (make-sparse-keymap "Probe")))
    (dotimes (_ n)
      (dotimes (_ 64)
        (setq selfgate-sink (rx--pcase-transform '(seq "a" digit)))
        (setq selfgate-sink (rx--to-expr '(or "a" "b")))
        (setq selfgate-sink (rx--interval-set-complement '((97 . 99))))
        (setq selfgate-sink (rx--normalize-char-pattern '(any "a-z")))
        (setq selfgate-sink (rx--atomic-regexp '(("a") . t)))
        (setq selfgate-sink (rx-to-string '(any "a-z")))
        (setq selfgate-sink (cl-member 'b '(a b c)))
        (setq selfgate-sink (cl-position 'b '(a b c)))
        (setq selfgate-sink (cl-ldiff '(a b c) '(d)))
        (setq selfgate-sink (make-list 3 'x))
        (setq selfgate-sink (easy-menu-binding menu))
        (setq selfgate-sink (easy-menu-get-map menu nil))
        (setq selfgate-sink (easy-menu-name-match 'item '(item . "Item")))
        (setq selfgate-sink (emacs-keymap-keymap-prompt menu))
        (setq selfgate-sink (mode-line-eol-desc))
        (setq selfgate-sink (mode-line-frame-control))
        (setq selfgate-sink (mode-line-window-control))
        (setq selfgate-sink (eldoc--supported-p))
        (setq selfgate-sink (easy-mmode-pretty-mode-name 'emacs-lisp-mode))
        (setq selfgate-sink (rx--enclose "[" '("a") "]"))))))

(defun selfgate-ad (n)
  "Find the third matching extension with a byte-compiled caller."
  (let ((case-fold-search t)
        (step (byte-compile
               '(lambda ()
                  (assoc-default "init.el"
                                 '(("\\.py\\'" . 1)
                                   ("\\.org\\'" . 2)
                                   ("\\.el\\'" . 3))
                                 #'string-match)))))
    (unless (eq (funcall step) 3)
      (error "Unexpected assoc-default warm-up result"))
    (dotimes (_ n)
      (setq selfgate-sink (funcall step)))
    (when (and (> n 0) (not (eq selfgate-sink 3)))
      (error "Unexpected assoc-default result"))))

(defun selfgate-trl (n)
  "Reload Tramp N times."
  (load (expand-file-name "tools/ai/selfgate/ir-tramp-rows.el") nil t t)
  (funcall (intern "selfgate-tramp-reload") n))

(defun selfgate-rhk (n)
  "Run a hook with 30 property-setting lambdas N times."
  (load (expand-file-name "tools/ai/selfgate/ir-tramp-rows.el") nil t t)
  (funcall (intern "selfgate-tramp-run-hooks") n))

(defun selfgate-efd (n)
  "Expand a relative file name containing a parent component."
  (dotimes (_ n)
    (setq selfgate-sink
          (expand-file-name "sub/../dir/file.el" "/usr/share/emacs/site-lisp/")))
  (when (> n 0)
    (unless (equal selfgate-sink "/usr/share/emacs/site-lisp/dir/file.el")
      (error "Unexpected expanded path"))))

;; Register these workloads only when selected, so their function cells
;; cannot change the FX registration of unrelated rows.
(when (equal (getenv "SELFGATE_ROW") "efh")
  (defun selfgate-efh (n)
    "Expand a relative name against a long, deep local base N times."
    (require 'tramp)
    (require 'epa-file)
    (epa-file-enable)
    (auto-compression-mode 1)
    (let ((base "/usr/share/emacs/site-lisp/fname-handlers1/abcdefghijklmnopqrstuvwxyz0123456789/ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789/"))
      (dotimes (_ n)
        (setq selfgate-sink (expand-file-name "sub/../dir/file.el" base)))
      (when (and (> n 0)
                 (not (equal selfgate-sink (concat base "dir/file.el"))))
        (error "Unexpected expanded path")))))

(when (equal (getenv "SELFGATE_ROW") "ftr")
  (defun selfgate-ftr (n)
    "Resolve an existing file five directories deep N times."
    (require 'tramp)
    (require 'epa-file)
    (epa-file-enable)
    (auto-compression-mode 1)
    (let* ((root (selfgate-fixture-path 'directory "ftr" "selfgate-ftr-"))
           (directory (concat root "/a/b/c/d/e"))
           (file (concat directory "/file.el")))
      (unwind-protect
          (progn
            (make-directory directory t)
            (write-region "" nil file nil 'silent)
            (let ((expected (concat (file-truename root) "/a/b/c/d/e/file.el")))
              (dotimes (_ n)
                (setq selfgate-sink (file-truename file)))
              (when (and (> n 0) (not (equal selfgate-sink expected)))
                (error "Unexpected truename"))))
        (delete-directory root t)))))

(when (member (getenv "SELFGATE_ROW") '("eth" "etn" "fth" "fta"))
  (defun selfgate--tramp-home (n workload)
    "Run WORKLOAD with the stock Tramp pair and a synthetic HOME."
    (require 'tramp)
    (let* ((root (selfgate-fixture-path 'directory "tramp-home" "selfgate-tilde-"))
           (project (concat root "/proj/"))
           (file (concat root "/x"))
           (process-environment (copy-sequence process-environment))
           (file-name-handler-alist
            (delq nil (mapcar (lambda (entry)
                               (when (memq (cdr entry)
                                           '(tramp-file-name-handler
                                             tramp-completion-file-name-handler))
                                 entry))
                             file-name-handler-alist))))
      (unwind-protect
          (progn
            (unless (= (length file-name-handler-alist) 2)
              (error "Expected the stock Tramp handler pair"))
            (make-directory project)
            (write-region "" nil file nil 'silent)
            (setenv "HOME" root)
            (funcall workload n file project))
        (delete-directory root t))))

  (defun selfgate-eth (n)
    "Expand a relative name against a tilde buffer directory."
    (selfgate--tramp-home
     n (lambda (count _file project)
         (let ((default-directory "~/proj/"))
           (dotimes (_ count)
             (setq selfgate-sink (expand-file-name "sub/a.el"))))
         (when (and (> count 0)
                    (not (equal selfgate-sink (concat project "sub/a.el"))))
           (error "Unexpected tilde directory expansion")))))

  (defun selfgate-etn (n)
    "Expand a tilde name when the buffer directory is nil."
    (selfgate--tramp-home
     n (lambda (count file _project)
         (let ((default-directory nil))
           (dotimes (_ count)
             (setq selfgate-sink (expand-file-name "~/x"))))
         (when (and (> count 0) (not (equal selfgate-sink file)))
           (error "Unexpected tilde name expansion")))))

  (defun selfgate-fth (n)
    "Resolve an existing file given as a tilde name."
    (selfgate--tramp-home
     n (lambda (count file project)
         (let ((default-directory project)
               (expected (file-truename file)))
           (dotimes (_ count)
             (setq selfgate-sink (file-truename "~/x")))
           (when (and (> count 0) (not (equal selfgate-sink expected)))
             (error "Unexpected tilde truename"))))))

  (defun selfgate-fta (n)
    "Resolve the same existing file given by its absolute name."
    (selfgate--tramp-home
     n (lambda (count file project)
         (let ((default-directory project)
               (expected (file-truename file)))
           (dotimes (_ count)
             (setq selfgate-sink (file-truename file)))
           (when (and (> count 0) (not (equal selfgate-sink expected)))
             (error "Unexpected absolute truename")))))))

(defun selfgate-dfr (n)
  "List Elisp sources in a fixed directory of 300 files."
  (let ((directory (getenv "SELFGATE_DFRDIR")))
    (dotimes (_ n)
      (setq selfgate-sink (directory-files directory nil "\\.el\\'")))
    (when (> n 0)
      (unless (= (length selfgate-sink) 150)
        (error "Unexpected directory match count")))))

(defun selfgate-gcf (n)
  "Run N steady full collections after loading the public fixture."
  (dolist (feature '(org org-agenda org-element tramp eshell gnus calendar
                     cc-mode python js css-mode sgml-mode flymake project
                     vc-git diff-mode dired-aux ibuffer erc rmail eww shr url
                     ert cl-lib seq map subr-x rx))
    (condition-case nil (require feature) (error nil)))
  (garbage-collect)
  (dotimes (_ n)
    (garbage-collect))
  (princ "IR-ROW-COMPLETE\n"))

(defun selfgate-crgn (n)
  "Comment a narrowed region of Lisp code and blank lines."
  (require 'newcomment)
  (let ((source (apply #'concat (make-list 128 "  (message \"one\")\n \t\n  (message \"two\")\n")))
        (expected (apply #'concat (make-list 128 "  ;; (message \"one\")\n \t\n  ;; (message \"two\")\n"))))
    (with-temp-buffer
      (emacs-lisp-mode)
      (dotimes (_ n)
        (erase-buffer)
        (insert "before\n" source "after\n")
        (save-restriction
          (narrow-to-region 8 (+ 8 (length source)))
          (comment-region (point-min) (point-max))
          (unless (equal (buffer-string) expected)
            (error "Unexpected comment-region result"))))))
  (princ "IR-ROW-COMPLETE\n"))

(defun selfgate-kbmi (n)
  "Insert 1000 characters through ordinary keyboard macro dispatch."
  (let ((text (make-string 1000 ?a))
        (buffer (generate-new-buffer " *selfgate-kbmi*")))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (dotimes (_ n)
            (erase-buffer)
            (execute-kbd-macro text)
            (unless (and (= (point) 1001) (equal (buffer-string) text))
              (error "Unexpected keyboard macro result"))))
      (kill-buffer buffer)))
  (princ "IR-ROW-COMPLETE\n"))

;; The windowed skjs row is loaded from ir-skjs-row.el. It runs one
;; warmed 50-search batch per iteration and uses SELFGATE_DDSKK.

(defun selfgate-mark1--markers ()
  "Create 1,000 markers before the edit point, with both insertion types."
  (let ((markers (make-vector 1000 nil)))
    (dotimes (i (length markers) markers)
      (aset markers i (copy-marker (1+ (% i 90)) (= (% i 2) 0))))))

(defun selfgate-mark1--abandon (probe)
  "Register unretained markers in PROBE for the GC control."
  (dotimes (i 1000)
    (puthash (copy-marker (1+ (% i 90)) (= (% i 2) 0)) t probe)))

(defun selfgate-mark1--edit (n operation abandoned)
  "Run N single-character edits at 101 after a dense marker chain."
  (with-temp-buffer
    (insert (make-string (if (eq operation 'delete-char) 2100 100) ?a))
    (let* ((step (byte-compile
                  (list 'lambda '(count)
                        (list 'dotimes '(_ count)
                              (list operation (if (eq operation 'insert) "x" 1))))))
           (markers (unless abandoned (selfgate-mark1--markers))))
      (when abandoned
        (let ((probe (make-hash-table :test 'eq :weakness 'key)))
          (selfgate-mark1--abandon probe)
          (garbage-collect)
          (garbage-collect)
          (unless (= (hash-table-count probe) 0)
            (error "Abandoned markers survived collection"))))
      (goto-char 101)
      (funcall step n)
      (unless (and (= (buffer-size)
                      (if (eq operation 'insert) (+ 100 n) (- 2100 n)))
                   (= (point) (if (eq operation 'insert) (+ 101 n) 101))
                   (or abandoned (= (marker-position (aref markers 999)) 10)))
        (error "Unexpected marker edit result"))))
  (princ "IR-ROW-COMPLETE\n"))

(defun selfgate-mark1-ins (n)
  (selfgate-mark1--edit n 'insert nil))

(defun selfgate-mark1-del (n)
  (selfgate-mark1--edit n 'delete-char nil))

(defun selfgate-mark1-gc (n)
  (selfgate-mark1--edit n 'insert t))

(when (let ((row (getenv "SELFGATE_ROW")))
        (and row (string-prefix-p "prim1-" row)))
  (defmacro selfgate-prim1-repeat (n expected &rest body)
    "Warm BODY at its measured callsite, then count N further executions."
    (declare (indent 2))
    `(progn
       ;; N=0 must execute the same site as N>0. A separate warm copy of
       ;; BODY leaves the loop site cold and perturbs runtime cache layout.
       ;; Both cohorts still execute BODY and write the sink N+1 times.
       (dotimes (_ (1+ ,n))
         (setq selfgate-sink (progn ,@body)))
       (unless (equal selfgate-sink ,expected)
         (error "Unexpected primitive result: %S" selfgate-sink))
       (princ "IR-ROW-COMPLETE\n")))

  (defun selfgate-prim1-gp (n)
    "Read repeatedly from one interval in a propertized buffer."
    (with-temp-buffer
      (insert "alpha beta\nsecond\n")
      (put-text-property 1 5 'face 'bold)
      (selfgate-prim1-repeat n 'bold
        (get-text-property 2 'face))))

  (defun selfgate-prim1-marker (n)
    "Keep an attached marker in its current buffer."
    (with-temp-buffer
      (insert "alpha 日本語\n")
      (let ((marker (copy-marker 2)))
        (selfgate-prim1-repeat n 3
          (marker-position (set-marker marker 3))))))

  (defun selfgate-prim1-substring (n)
    "Copy a range containing multibyte text without intervals."
    (with-temp-buffer
      (insert (propertize "abc 日本語" 'face 'bold))
      (selfgate-prim1-repeat n "bc 日本"
        (buffer-substring-no-properties 2 7))))

  (defun selfgate-prim1-eol (n)
    "Find the current line end in a multiline buffer."
    (with-temp-buffer
      (insert "alpha beta\nsecond\n")
      (goto-char 9)
      (selfgate-prim1-repeat n 11
        (line-end-position))))

  (defun selfgate-prim1-decode (n)
    "Decode mixed ASCII and Japanese UTF-8 bytes."
    (let ((bytes (unibyte-string 97 98 99 32 230 151 165 230 156 172 232 170 158)))
      (selfgate-prim1-repeat n "abc 日本語"
        (decode-coding-string bytes 'utf-8))))

  (defun selfgate-prim1-word (n)
    "Move forward over a word in a propertized buffer."
    (with-temp-buffer
      (insert "alpha beta\nsecond\n")
      (put-text-property 1 5 'face 'bold)
      (selfgate-prim1-repeat n '(t 6)
        (goto-char 1)
        (list (forward-word 1) (point)))))

  (defun selfgate-prim1-column (n)
    "Find point's column on an ASCII line."
    (with-temp-buffer
      (insert "alpha beta\nsecond\n")
      (goto-char 9)
      (selfgate-prim1-repeat n 8
        (current-column))))

  (defun selfgate-prim1-skip (n)
    "Skip word syntax backward in a propertized buffer."
    (with-temp-buffer
      (insert "alpha beta\nsecond\n")
      (put-text-property 1 5 'face 'bold)
      (selfgate-prim1-repeat n '(-5 1)
        (goto-char 6)
        (list (skip-syntax-backward "w") (point)))))

  (defun selfgate-prim1-syntax (n)
    "Resolve a one-character syntax descriptor."
    (selfgate-prim1-repeat n '(2)
      (string-to-syntax "w")))

  (defun selfgate-prim1-silent (n)
    "Enter and leave a clean buffer's silent modification scope."
    (with-temp-buffer
      (insert "alpha 日本語\n")
      (set-buffer-modified-p nil)
      (selfgate-prim1-repeat n nil
        (with-silent-modifications nil))
      (when (buffer-modified-p)
        (error "Silent modification left the buffer modified"))))

  (defun selfgate-prim1-regexp-miss (n)
    "Compile and match N distinct non-literal regexps."
    (let ((suffixes (mapcar #'number-to-string (number-sequence 1 1000)))
          (case-fold-search nil))
      (dotimes (_ n)
        (let* ((suffix (pop suffixes))
               (re (concat "a[bc]+" (string 92 124) suffix)))
          (setq selfgate-sink (string-match re " xx abcb zz"))))
      (unless (or (= n 0) (equal selfgate-sink 4))
        (error "Unexpected regexp match"))
      (princ "IR-ROW-COMPLETE\n")))

  (defun selfgate-prim1-regexp-quote (n)
    "Quote metacharacters in a plain string."
    (selfgate-prim1-repeat n "a\\.b\\[cd]\\?"
      (regexp-quote "a.b[cd]?"))))

(when (string-prefix-p "fmt-" (or (getenv "SELFGATE_ROW") ""))
  (load (expand-file-name "../../../bench/census/fmt1.el"
                          (file-name-directory load-file-name))
        nil t t))

(when (string-prefix-p "fmt2-" (or (getenv "SELFGATE_ROW") ""))
  (defun selfgate-fmt2-three-loop (n)
    (let ((i 0))
      (while (< i n)
        (setq selfgate-sink (format "%d-%s-%05d" i "abc" i)
              i (1+ i)))))

  (defun selfgate-fmt2-plain-loop (n)
    (let ((i 0))
      (while (< i n)
        (setq selfgate-sink (format "%s-%d" "abc" i)
              i (1+ i)))))

  (defun selfgate-fmt2-run (n loop expected)
    (funcall loop n)
    (when (> n 0)
      (unless (equal selfgate-sink expected)
        (error "Unexpected format result %S" selfgate-sink)))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-fmt2-three (n)
    (let ((digits (number-to-string (1- n))))
      (selfgate-fmt2-run n #'selfgate-fmt2-three-loop
                         (concat digits "-abc-"
                                 (make-string (max 0 (- 5 (length digits))) ?0)
                                 digits))))

  (defun selfgate-fmt2-plain (n)
    (selfgate-fmt2-run n #'selfgate-fmt2-plain-loop (concat "abc-" (number-to-string (1- n)))))

  (defun selfgate-fmt2-byte (n)
    (let ((loop (byte-compile (symbol-function 'selfgate-fmt2-plain-loop))))
      (unless (byte-code-function-p loop) (error "Expected a byte-code caller"))
      (selfgate-fmt2-run n loop (concat "abc-" (number-to-string (1- n)))))))

(defvar selfgate-pipe-reply-text "")

(defun selfgate-pipe-reply (n)
  "Send eight bytes through `cat' and wait for them, N times."
  (let ((p (make-process :name "selfgate-cat" :command (list "cat")
                         :coding 'binary :connection-type 'pipe :noquery t
                         :filter (lambda (_ s)
                                   (setq selfgate-pipe-reply-text
                                         (concat selfgate-pipe-reply-text s))))))
    (dotimes (_ n)
      (setq selfgate-pipe-reply-text "")
      (process-send-string p "abcdefgh")
      (while (< (length selfgate-pipe-reply-text) 8)
        (accept-process-output p 10)))
    (delete-process p)
    (princ "IR-ROW-COMPLETE\n")))

(defun selfgate-run ()
  "Run the row named by SELFGATE_ROW for SELFGATE_N iterations."
  (setq gc-cons-threshold most-positive-fixnum)
  (let ((row (getenv "SELFGATE_ROW"))
        (n (string-to-number (getenv "SELFGATE_N"))))
    (if (string-prefix-p "fmt-" row)
        (progn
          (fmt1-run (intern row) n)
          (princ "IR-ROW-COMPLETE\n"))
      (funcall (intern (concat "selfgate-" row)) n))))

(when (member (getenv "SELFGATE_ROW")
              '("fill-region-el" "rx-sentence-end" "rx-ja-class"
                "str-mb-aref-walk" "fill-paragraph-ja" "forward-sentence"))
  (defvar selfgate-fill1-subr
    (expand-file-name "../../../vendor/emacs-lisp/subr.el"
                      (file-name-directory load-file-name)))
  (defvar selfgate-fill1-sentence
    (concat (make-string 59 ?a) ".  Next sentence."))
  (defvar selfgate-fill1-japanese
    "日本語の文章を編集するとき、行の途中で改行します。括弧（日本語）や句読点の位置を調べます。")

  (defun selfgate-fill-region-el (n)
    (let ((sample (with-temp-buffer
                    (insert-file-contents selfgate-fill1-subr)
                    (forward-line 200)
                    (buffer-substring-no-properties (point-min) (point))))
          (fill-column 70))
      (with-temp-buffer
        (emacs-lisp-mode)
        (dotimes (_ n)
          (erase-buffer)
          (insert sample)
          (goto-char (point-min))
          (fill-region (point-min) (point-max))
          (when (equal sample (buffer-string))
            (error "fill-region did not edit subr.el")))))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-rx-sentence-end (n)
    (let ((regexp (sentence-end))
          (search (byte-compile
                   (lambda (regexp bound count)
                     (dotimes (_ count)
                       (goto-char (point-min))
                       (setq selfgate-sink (re-search-forward regexp bound)))))))
      (with-temp-buffer
        (insert selfgate-fill1-sentence)
        (let ((bound (copy-marker (point-max) t)))
          (funcall search regexp bound 1)
          (funcall search regexp bound n)
          (unless (= selfgate-sink 63)
            (error "Unexpected sentence-end match")))))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-rx-ja-class (n)
    (let ((search (byte-compile
                   (lambda (count)
                     (dotimes (_ count)
                       (goto-char (point-min))
                       (setq selfgate-sink (re-search-forward "[ぁ-ん]+")))))))
      (with-temp-buffer
        (insert "日本語あいうえお混在")
        (goto-char 6)
        (insert "隙")
        (delete-char -1)
        (funcall search 1)
        (funcall search n)
        (unless (= selfgate-sink 9)
          (error "Unexpected hiragana match"))))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-str-mb-aref-walk (n)
    (let ((text (make-string 1000 ?あ))
          (walk (byte-compile
                 (lambda (text count)
                   (let ((i 0) (ch ?あ))
                     (dotimes (_ count)
                       (setq ch (aref text i) i (1+ i))
                       (when (= i 1000) (setq i 0)))
                     ch)))))
      (unless (= (funcall walk text n) ?あ)
        (error "Unexpected multibyte character")))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-fill-paragraph-ja (n)
    (let ((fill-column 30))
      (dotimes (_ n)
        (with-temp-buffer
          (insert selfgate-fill1-japanese selfgate-fill1-japanese)
          (goto-char (point-min))
          (fill-paragraph)
          (unless (> (count-lines (point-min) (point-max)) 1)
            (error "fill-paragraph did not wrap Japanese text")))))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-forward-sentence (n)
    (with-temp-buffer
      (insert selfgate-fill1-sentence)
      (dotimes (_ n)
        (goto-char (point-min))
        (forward-sentence))
      (when (and (> n 0) (/= (point) 61))
        (error "Unexpected forward-sentence destination")))
    (princ "IR-ROW-COMPLETE\n")))

(defun selfgate-tadd (n)
  "Add a list4 timestamp and a one-second list4 timestamp."
  (let ((current-time-list t))
    (dotimes (_ n)
      (setq selfgate-sink
            (time-add '(26700 12345 678901 234000) '(0 1 0 0))))
    (when (> n 0)
      (unless (equal selfgate-sink '(26700 12346 678901 234000))
        (error "Unexpected time-add result")))))

(defun selfgate-tsub (n)
  "Subtract two list4 timestamps with nearby seconds."
  (let ((current-time-list t))
    (dotimes (_ n)
      (setq selfgate-sink
            (time-subtract '(26700 12345 678901 234000)
                           '(26700 12000 0 0))))
    (when (> n 0)
      (unless (equal selfgate-sink '(0 345 678901 234000))
        (error "Unexpected time-subtract result")))))

(defun selfgate-regexp-parity (row n)
  "Run N byte-compiled iterations of regexp census ROW."
  (load (expand-file-name "bench/census/regexp-parity1.el") nil t t)
  (regexp-parity-main row n)
  (princ "IR-ROW-COMPLETE\n"))

(defun selfgate-rxb (n)
  "Miss a raw-byte set in a short ASCII string."
  (selfgate-regexp-parity "P2" n))

(defun selfgate-rxc (n)
  "Compile distinct literal regexps and match them."
  (selfgate-regexp-parity "P3" n))

(defun selfgate-rxf (n)
  "Match a folded letter range."
  (selfgate-regexp-parity "P4" n))

(defun selfgate-rxk (n)
  "Match an anchored alphanumeric class."
  (selfgate-regexp-parity "P5" n))

(defun selfgate-rxe (n)
  "Match a cached short literal through string-match."
  (selfgate-regexp-parity "P6" n))

(defun selfgate-rxl (n)
  "Check a literal at a fixed buffer position with looking-at."
  (selfgate-regexp-parity "P7" n))

(defun selfgate-rxm (n)
  "Miss a literal in the entire subr.el buffer."
  (selfgate-regexp-parity "P8" n))

(defun selfgate-rxd (n)
  "Search the subr.el buffer for leading defun forms with captures."
  (selfgate-regexp-parity "P9" n))

(defun selfgate-rxscan (n kind regexp expected)
  "Scan the regexp benchmark corpus N times with KIND."
  (let ((scan
         (byte-compile
          (lambda (kind regexp n subject)
            (let ((total 0))
              (dotimes (_ n)
                (cond
                 ((eq kind 'string)
                  (when (string-match regexp subject)
                    (setq total (1+ total))))
                 ((eq kind 'backward)
                  (goto-char (point-max))
                  (while (re-search-backward regexp nil t)
                    (setq total (1+ total))))
                 ((eq kind 'lines)
                  (goto-char (point-min))
                  (while (and (not (eobp)) (re-search-forward regexp nil t))
                    (setq total (1+ total))
                    (forward-char 1)))
                 (t
                  (goto-char (point-min))
                  (while (re-search-forward regexp nil t)
                    (setq total (1+ total))))))
              total)))))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "vendor/emacs-lisp/subr.el"))
      (fundamental-mode)
      (let* ((subject (when (eq kind 'string) (buffer-string)))
             ;; Prime the same regexp and subject caches used in the timed calls.
             (warm (funcall scan kind regexp 1 subject))
             (result (funcall scan kind regexp n subject)))
        (unless (and (= warm expected) (= result (* n expected)))
          (error "Unexpected scan count for %S: %S, %S" regexp warm result))))
    (princ "IR-ROW-COMPLETE\n")))

(defun selfgate-rxscan-buffer-miss (n)
  (selfgate-rxscan n 'forward "qqzzx[0-9]" 0))

(defun selfgate-rxscan-string-miss (n)
  (selfgate-rxscan n 'string "qqzzx[0-9]" 0))

(defun selfgate-rxscan-nested-miss (n)
  (selfgate-rxscan n 'forward "\\([a-z]+-\\)*[a-z]+@@" 0))

(defun selfgate-rxscan-alternation (n)
  (selfgate-rxscan n 'forward "\\(foo\\|when\\|unless\\)" 336))

(defun selfgate-rxscan-defun (n)
  (selfgate-rxscan n 'forward "(defun \\([^ ]+\\)" 283))

(defun selfgate-rxscan-lines (n)
  (selfgate-rxscan n 'lines "^.*$" 8099))

(defun selfgate-rxscan-backward-bol (n)
  (selfgate-rxscan n 'backward "^(def" 474))

(defun selfgate-rxscan-backward-hyphen (n)
  (selfgate-rxscan n 'backward "[a-z]+-" 7335))

(defun selfgate-rxscan-negated-line (n)
  "Measure the bytes consumed by the negated-class looking-at benchmark."
  (with-temp-buffer
    (insert (make-string 8192 ?x) "\n")
    (goto-char (point-min))
    (let ((run (byte-compile (lambda () (looking-at "[^\n]*")))))
      (unless (and (funcall run) (= (match-end 0) 8193))
        (error "Unexpected negated repeat warm-up endpoint"))
      (dotimes (_ n)
        (unless (and (funcall run) (= (match-end 0) 8193))
          (error "Unexpected negated repeat endpoint")))))
  (princ "IR-ROW-COMPLETE\n"))

(defun selfgate-rxscan-string-suffix (n)
  "Measure a short absolute-end suffix after a long, prepared string."
  (let* ((subject (concat (make-string 8192 ?!) "/file.el"))
         (run (byte-compile (lambda () (string-match-p "\\.el\\'" subject)))))
    (unless (= (funcall run) 8197)
      (error "Unexpected string suffix warm-up position"))
    (dotimes (_ n)
      (unless (= (funcall run) 8197)
        (error "Unexpected string suffix position"))))
  (princ "IR-ROW-COMPLETE\n"))

(defun selfgate-rxscan-range (n)
  (selfgate-rxscan n 'forward "[a-z]+" 47441))
;; Keep these definitions out of the registration state of other rows.
(when (string-prefix-p "rxcall-" (or (getenv "SELFGATE_ROW") ""))
  ;; Keep the literal regexp object stable across calls. Warm each runner
  ;; before measuring it so the rows measure repeated dispatch and matching.
  (defun selfgate-rxcall-buffer (n text start runner expected)
    (with-temp-buffer
      (insert text)
      (funcall runner 1 start)
      (unless (equal selfgate-sink expected)
        (error "Unexpected regexp buffer result: %S" selfgate-sink))
      (funcall runner n start)
      (unless (equal selfgate-sink expected)
        (error "Unexpected regexp buffer result: %S" selfgate-sink))
      (princ "IR-ROW-COMPLETE\n")))

  (defun selfgate-rxcall-forward (n)
    "Search forward once from the same point on each iteration."
    (selfgate-rxcall-buffer
     n "  word more" 1
     (byte-compile (lambda (count start)
                     (dotimes (_ count)
                       (goto-char start)
                       (setq selfgate-sink (re-search-forward "[a-z]+" nil t)))))
     7))

  (defun selfgate-rxcall-backward (n)
    "Search backward once from the same point on each iteration."
    (selfgate-rxcall-buffer
     n "  abc-def xx" 13
     (byte-compile (lambda (count start)
                     (dotimes (_ count)
                       (goto-char start)
                       (setq selfgate-sink (re-search-backward "[a-z]+-" nil t)))))
     5))

  (defun selfgate-rxcall-looking-at (n)
    "Match a short line at point and record the span."
    (selfgate-rxcall-buffer
     n "a short line" 1
     (byte-compile (lambda (count start)
                     (goto-char start)
                     (dotimes (_ count)
                       (setq selfgate-sink (looking-at "[^\n]*")))))
     t))

  (defun selfgate-rxcall-string (n runner expected)
    (funcall runner 1)
    (unless (equal selfgate-sink expected)
      (error "Unexpected regexp string result: %S" selfgate-sink))
    (funcall runner n)
    (unless (equal selfgate-sink expected)
      (error "Unexpected regexp string result: %S" selfgate-sink))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-rxcall-string-hit (n)
    "Search a short string and record a subexpression."
    (selfgate-rxcall-string
     n (byte-compile (lambda (count)
                       (dotimes (_ count)
                         (setq selfgate-sink (string-match "b\\(c+\\)d" "xxabccdyy")))))
     3))

  (defun selfgate-rxcall-string-miss (n)
    "Miss a short regexp in a short string."
    (selfgate-rxcall-string
     n (byte-compile (lambda (count)
                       (dotimes (_ count)
                         (setq selfgate-sink (string-match "b\\(c+\\)e" "xxabccdyy")))))
     nil))

  (defun selfgate-rxcall-string-p (n)
    "Search a short string without recording a match."
    (selfgate-rxcall-string
     n (byte-compile (lambda (count)
                       (dotimes (_ count)
                         (setq selfgate-sink (string-match-p "\\.el\\'" "/usr/share/emacs/foo.el")))))
     20))

  (defun selfgate-rxcall-string-p-miss (n)
    "Miss a short regexp without recording match data."
    (selfgate-rxcall-string
     n (byte-compile (lambda (count)
                       (dotimes (_ count)
                         (setq selfgate-sink (string-match-p "\\.el\\'" "/usr/share/emacs/foo.ec")))))
     nil))

  (defun selfgate-rxcall-matched-buffer (n start text form expected)
    "Run FORM at START against 40 copies of TEXT in either engine."
    (selfgate-rxcall-buffer
     n (apply #'concat (make-list 40 text)) start
     (byte-compile `(lambda (count _start)
                      (dotimes (_ count)
                        (goto-char ,start)
                        (setq selfgate-sink ,form))))
     expected))

  (defun selfgate-rxcall-forward-matched (n)
    (selfgate-rxcall-matched-buffer
     n 1 "some words here and foo-bar there\n"
     '(re-search-forward "[a-z]+" nil t) 5))

  (defun selfgate-rxcall-backward-matched (n)
    (selfgate-rxcall-matched-buffer
     n 60 "some words here and foo-bar there\n"
     '(re-search-backward "[a-z]+-" nil t) 57))

  (defun selfgate-rxcall-forward-symbol (n)
    (selfgate-rxcall-matched-buffer
     n 1 "some words here and foo-bar there\n"
     '(re-search-forward "\\_<[a-z-]+\\_>" nil t) 5))

  (defun selfgate-rxcall-forward-word (n)
    (selfgate-rxcall-matched-buffer
     n 1 "some words here and foo-bar there\n"
     '(re-search-forward "\\<\\w+\\>" nil t) 5))

  (defun selfgate-rxcall-looking-at-p (n)
    (selfgate-rxcall-matched-buffer
     n 1 "some words here and foo-bar there\n"
     '(looking-at-p "[a-z]+") t))

  (defun selfgate-rxcall-forward-kana (n)
    (selfgate-rxcall-matched-buffer
     n 1 "  かなカナ 日本語\n" '(re-search-forward "[かな]+" nil t) 5))

  (defun selfgate-rxcall-forward-japanese-word (n)
    (selfgate-rxcall-matched-buffer
     n 1 "  かなカナ 日本語\n" '(re-search-forward "\\w+" nil t) 7))

  (defun selfgate-rxcall-forward-emoji-ascii (n)
    (selfgate-rxcall-matched-buffer
     n 1 "😀abc 日本語\n" '(re-search-forward "[a-z]+" nil t) 5))

  (defun selfgate-rxcall-forward-emoji-word (n)
    (selfgate-rxcall-matched-buffer
     n 1 "😀abc 日本語\n" '(re-search-forward "\\w+" nil t) 5))

  (defun selfgate-rxcall-replace (n)
    "Replace one match per trip, restoring the original text for the next trip."
    (selfgate-rxcall-buffer
     n "some words here and foo-bar there\n" 1
     (byte-compile (lambda (count start)
                     (dotimes (_ count)
                       (goto-char start)
                       (re-search-forward "\\(some\\)" nil t)
                       (replace-match "\\1" t)
                       (setq selfgate-sink (point)))))
     5)))

(defvar selfgate-native-comp-fixture)

(when (equal (getenv "SELFGATE_ROW") "natentry-available")
  (defvar selfgate-natentry-available-value)
  (defun selfgate-natentry-available (n)
    "Measure repeated public native compiler availability queries."
    (let ((available selfgate-natentry-available-value))
      (pcf-ir-request 0)
      (dotimes (_ n)
        (unless (eq (native-comp-available-p) available)
          (error "Native compiler availability changed")))
      (pcf-ir-request 1))
    (princ "IR-ROW-COMPLETE\n")))

(defun selfgate-native-comp-workload (n name input expected)
  "Measure NAME from a native unit or the explicit control bytecode."
  (let* ((directory (make-temp-file "selfgate-native-comp-" t))
         (home (getenv "HOME"))
         (user-emacs-directory (file-name-as-directory
                                (expand-file-name "emacs" directory)))
         (native-comp-eln-load-path (list (expand-file-name "eln" directory)))
         (file (getenv "SELFGATE_NC_WORKLOAD"))
         (bytecode (equal (getenv "SELFGATE_NC_TIER") "bytecode")))
    (unwind-protect
        (progn
          (setenv "HOME" (expand-file-name "home" directory))
          (make-directory (getenv "HOME"))
          (make-directory user-emacs-directory)
          (make-directory (car native-comp-eln-load-path))
          (unless file
            (when bytecode (error "Missing bytecode control fixture"))
            (require 'nelisp-comp)
            (unless (nelisp-comp--initialize-backend)
              (error "Native compilation benchmark backend unavailable"))
            (setq file (native-compile selfgate-native-comp-fixture
                                       (expand-file-name "workload.eln" directory))))
          (if bytecode (load file nil t t) (native-elisp-load file))
          (let ((function (symbol-function name)))
            (unless (and (if bytecode (byte-code-function-p function)
                           (subr-native-elisp-p function))
                         (eql (funcall function input) expected))
              (error "Unexpected native compilation benchmark tier or result"))
            (dotimes (_ n)
              (unless (eql (funcall function input) expected)
                (error "Unexpected benchmark result for %S" name))))
          (princ "NC-ROW-COMPLETE\n"))
      (setenv "HOME" home)
      (delete-directory directory t))))

(defun selfgate-dired-500 (n)
  "Create Dired buffers for a 500-file directory N times after warming."
  (require 'dired)
  (let ((directory (make-temp-file "selfgate-dired-" t))
        (dired-listing-switches "-al")
        (dired-use-ls-dired t))
    (unwind-protect
        (progn
          (dotimes (i 500)
            (write-region "" nil (expand-file-name (format "file-%03d" i)
                                                   directory)
                          nil 'silent))
          (dotimes (_ (1+ n))
            (let ((buffer (dired-noselect directory)))
              (with-current-buffer buffer
                (goto-char (point-min))
                (unless (and (dired-goto-file (expand-file-name "file-499" directory))
                             (equal (dired-get-filename 'no-dir) "file-499"))
                  (error "Dired fixture lost its last filename")))
              (kill-buffer buffer))))
      (delete-directory directory t)))
  (princ "IR-ROW-COMPLETE\n"))

(defun selfgate-describe-variable (n)
  "Render fill-column help N times after warming."
  (require 'help-fns)
  (let ((help-window-select nil)
        (inhibit-message t))
    (dotimes (_ (1+ n))
      (describe-variable 'fill-column)
      (with-current-buffer "*Help*"
        (goto-char (point-min))
        (unless (search-forward "Its value is" nil t)
          (error "Describe-variable produced no value")))
      (kill-buffer "*Help*")))
  (princ "IR-ROW-COMPLETE\n"))

;; Install these definitions only for their rows so unrelated measurements
;; keep the same FX registration state.
(when (member (getenv "SELFGATE_ROW") '("evalx-small" "evalx-macro" "evalx-expand"))
  (require 'cl-lib)
  (defvar selfgate-evalx-form
    '(let ((s 0))
       (cl-loop for x in '(1 2 3) do (cl-incf s x))
       (pcase s (6 (when t 'ok)) (_ 'no))))

  (defun selfgate-evalx-small (n)
    (dotimes (_ n)
      (unless (eq (eval '(let ((a 1)) (+ a 2)) t) 3)
        (error "Unexpected small eval result")))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-evalx-macro (n)
    (dotimes (_ n)
      (unless (eq (eval selfgate-evalx-form t) 'ok)
        (error "Unexpected macro eval result")))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-evalx-expand (n)
    (let ((form nil))
      (dotimes (_ n)
        (setq form (macroexpand-all selfgate-evalx-form)))
      (when (> n 0)
        (unless (and (not (equal form selfgate-evalx-form))
                     (eq (eval form t) 'ok))
          (error "Unexpected macro expansion result"))))
    (princ "IR-ROW-COMPLETE\n")))

;; These rows evaluate the loop as a top-level lexical form.  A loop in the
;; runner itself would exercise FX function compilation instead.
(when (member (getenv "SELFGATE_ROW")
              '("evaltop-empty" "evaltop-push" "evaltop-while"
                "evaltop-string" "evaltop-hash" "evaltop-word"))
  (defun selfgate-evaltop-empty (n)
    (eval `(let ((count ,n)) (dotimes (i count))) t)
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-evaltop-push (n)
    (eval `(let ((count ,n))
             (dotimes (i count)
               (let (l) (push (% (* i 7919) 10007) l))))
          t)
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-evaltop-while (n)
    (unless (eq (eval `(let ((i 0) (count ,n))
                        (while (< i count)
                          (setq i (1+ i)))
                        i)
                      t)
                n)
      (error "Unexpected while result"))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-evaltop-string (n)
    (eval `(let ((count ,n))
             (dotimes (i count) (number-to-string i)))
          t)
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-evaltop-hash (n)
    (unless (eq (eval `(let ((count ,n) (h (make-hash-table :test 'equal)))
                        (dotimes (i count)
                          (puthash (number-to-string i) i h))
                        (hash-table-count h))
                      t)
                n)
      (error "Unexpected hash count"))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-evaltop-word (n)
    (with-temp-buffer
      (insert (apply #'concat (make-list 10000 "word ")))
      (goto-char (point-min))
      (eval `(let ((count ,n)) (dotimes (i count) (forward-word 1))) t)
      (unless (= (point) (max 1 (* 5 n)))
        (error "Unexpected word position")))
    (princ "IR-ROW-COMPLETE\n")))

(when (member (getenv "SELFGATE_ROW")
              '("evaltop-load-empty" "evaltop-load-push" "evaltop-load-while"
                "evaltop-load-string" "evaltop-load-hash" "evaltop-load-word"))
  (defun selfgate-evaltop-load (source n)
    (let ((file (make-temp-file "selfgate-evaltop-" nil ".el")))
      (unwind-protect
          (progn
            (write-region
             (concat ";;; -*- lexical-binding: t; -*-\n"
                     (format source n) "\n")
             nil file nil 'silent)
            (load file nil t t))
        (delete-file file)))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-evaltop-load-empty (n)
    (selfgate-evaltop-load "(let ((count %05d)) (dotimes (i count)))" n))

  (defun selfgate-evaltop-load-push (n)
    (selfgate-evaltop-load
     "(let ((count %05d)) (dotimes (i count) (let (l) (push (%% (* i 7919) 10007) l))))"
     n))

  (defun selfgate-evaltop-load-while (n)
    (selfgate-evaltop-load
     "(let ((count %05d) (i 0)) (while (< i count) (setq i (1+ i))))"
     n))

  (defun selfgate-evaltop-load-string (n)
    (selfgate-evaltop-load
     "(let ((count %05d)) (dotimes (i count) (number-to-string i)))"
     n))

  (defun selfgate-evaltop-load-hash (n)
    (selfgate-evaltop-load
     "(let ((count %05d) (h (make-hash-table :test 'equal)))
        (dotimes (i count) (puthash (number-to-string i) i h))
        (unless (= (hash-table-count h) count) (error \"Unexpected hash count\")))"
     n))

  (defun selfgate-evaltop-load-word (n)
    (with-temp-buffer
      (insert (apply #'concat (make-list 10000 "word ")))
      (goto-char (point-min))
      (selfgate-evaltop-load
       "(let ((count %05d)) (dotimes (i count) (forward-word 1)))"
       n)
      (unless (= (point) (max 1 (* 5 n)))
        (error "Unexpected word position")))))

(when (equal (getenv "SELFGATE_ROW") "lookup-status")

;; Status-separation target: plain nil and integer zero must remain bound.
(defvar selfgate-lookup-status-nil nil)
(defvar selfgate-lookup-status-zero 0)
(defun selfgate-lookup-status (n)
  "Read plain nil/zero through boundp and symbol-value, with checked results."
  (dotimes (_ n)
    (unless (and (boundp 'selfgate-lookup-status-nil)
                 (boundp 'selfgate-lookup-status-zero)
                 (null (symbol-value 'selfgate-lookup-status-nil))
                 (= (symbol-value 'selfgate-lookup-status-zero) 0))
      (error "Plain lookup lost nil or zero")))
  (princ "IR-ROW-COMPLETE\n")))

(when (equal (getenv "SELFGATE_ROW") "gelc")
  (autoload 'selfgate-gelc
    (expand-file-name "ir-gelc-row.el" (file-name-directory load-file-name))))

(provide 'ir-rows)
;;; ir-rows.el ends here

(defun selfgate-primitive-buffer (n operation expected &optional markers)
  "Run a bytecode OPERATION N times and check its buffer and MARKERS."
  (with-temp-buffer
    (insert "abc\ndef\n")
    (when markers
      (setq markers (make-vector markers nil))
      (dotimes (i (length markers))
        (aset markers i (copy-marker (1+ (% i 3))))))
    (goto-char 3)
    (let ((result (funcall (byte-compile operation) n)))
      (unless (and (equal (list (buffer-size) (point) result)
                          (funcall expected n))
                   (or (not markers)
                       (and (= (marker-position (aref markers 0)) 1)
                            (= (marker-position (aref markers 2)) 3))))
        (error "Unexpected primitive workload result")))
    (princ "IR-ROW-COMPLETE\n")))

(defun selfgate-pf-insert (n)
  (selfgate-primitive-buffer n '(lambda (n) (dotimes (_ n) (insert "x")))
                             (lambda (n) (list (+ 8 n) (+ 3 n) nil))))

(defun selfgate-pf-delete (n)
  (selfgate-primitive-buffer n '(lambda (n) (dotimes (_ n) (insert "x") (delete-char -1)))
                             (lambda (_) '(8 3 nil))))

(defun selfgate-pf-eol (n)
  (selfgate-primitive-buffer n '(lambda (n) (let (end)
                                             (dotimes (_ n) (setq end (line-end-position)))
                                             end))
                             (lambda (n) (list 8 3 (and (> n 0) 4)))))

(defun selfgate-pf-markers (n)
  (selfgate-primitive-buffer n '(lambda (n) (dotimes (_ n) (insert "x")))
                             (lambda (n) (list (+ 8 n) (+ 3 n) nil)) 1000))

(defun selfgate-ekbd (n)
  "Execute a 1000-character keyboard macro N times."
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (fundamental-mode)
    (let ((keys (make-string 1000 ?a)))
      (dotimes (_ n)
        (erase-buffer)
        (execute-kbd-macro keys)
        (unless (= (buffer-size) 1000) (error "Keyboard macro lost input"))))))

(defun selfgate-eob (n)
  "Enumerate commands from the live obarray, with an empty prefix."
  (dotimes (_ n)
    (setq selfgate-sink (all-completions "" obarray #'commandp))))

(defvar selfgate-ebp-value nil)
(defun selfgate-ebp (n)
  "Query bound and void value/function cells N times."
  (dotimes (_ n)
    (setq selfgate-sink
          (list (boundp 'selfgate-ebp-value) (boundp 'selfgate-ebp-void)
                (fboundp 'car) (fboundp 'selfgate-ebp-void)))))

(defvar selfgate-edcl-value 0)
(defun selfgate-edcl-call (value)
  "Read an existing special through a source-created declared binding."
  (defvar selfgate-edcl-value)
  (let ((selfgate-edcl-value value))
    (symbol-value 'selfgate-edcl-value)))
(defun selfgate-edcl (n)
  "Call a runtime-created closure with an existing special declaration."
  (dotimes (_ n)
    (unless (= (selfgate-edcl-call 37) 37)
      (error "Lost special declaration binding")))
  (unless (= selfgate-edcl-value 0) (error "Leaked special binding")))

(defun selfgate-sfi (n)
  "Insert a character and ask a syntax class regexp N times in a buffer with 6000 face runs.
The first question after an edit must not walk every run.  Setup cancels in the N minus 0 difference."
  (with-temp-buffer
    (dotimes (_ 20000)
      (insert "some words of text on a line of sixty characters, more or less\n"))
    (dotimes (i 6000)
      (put-text-property (+ 1 (* i 100)) (+ 40 (* i 100)) 'face 'bold))
    (setq-local parse-sexp-lookup-properties t)
    (setq selfgate-sink (progn (goto-char 600001) (looking-at "\\S-+q")))
    (dotimes (_ n)
      (goto-char 600001)
      (insert "a")
      (goto-char 600001)
      (setq selfgate-sink
            (looking-at "\\(\\\\\\[\\|\\(#\\+begin_\\|\\\\begin{\\)\\S-+\\)"))))
  (princ "IR-ROW-COMPLETE\n"))

(defun selfgate-sfx (n)
  "Search after a face change in a 1.2 MB buffer with 6000 face runs.
One `category' key and one `syntax-table' key sit far from the search, and
`parse-sexp-lookup-properties' is on.  Before the key ranges were used, each
search walked all 6000 intervals; now it visits only the two keyed ones.
The tree of the intervals takes its shape from node addresses, so the depth of
one place differs from run to run (recounts of one binary spread by 20 %).
The changes therefore go to 5000 different runs, and each one is a real change:
italic in one pass, bold again in the next.
Setup is the same at every N and cancels in the N minus 0 difference."
  (with-temp-buffer
    (dotimes (_ 20000)
      (insert "some words of text on a line of sixty characters, more or less\n"))
    (dotimes (i 6000)
      (put-text-property (+ 1 (* i 100)) (+ 40 (* i 100)) 'face 'bold))
    (put-text-property 5 9 'category 'selfgate-sfx-category)
    (put-text-property 700000 700001 'syntax-table '(1))
    (setq-local parse-sexp-lookup-properties t)
    (dotimes (i n)
      (let ((pos (+ 110 (* 100 (% (* i 2437) 5000)))))
        (goto-char pos)
        (put-text-property pos (1+ pos) 'face
                           (if (= 0 (% (/ i 5000) 2)) 'italic 'bold)))
      (setq selfgate-sink
            (looking-at "\\(\\\\\\[\\|\\(#\\+begin_\\|\\\\begin{\\)\\S-+\\)"))))
  (princ "IR-ROW-COMPLETE\n"))

(defun selfgate-dlcf (n)
  "let of an automatically buffer-local variable (case-fold-search)."
  (let (r) (dotimes (_ n) (setq r (let ((case-fold-search t)) (current-buffer)))) (setq selfgate-sink r)))

(defun selfgate-bpcf (n)
  "boundp of an automatically buffer-local variable."
  (let (r) (dotimes (_ n) (setq r (boundp 'case-fold-search))) (setq selfgate-sink r)))

(defun selfgate-svcf (n)
  "symbol-value of an automatically buffer-local variable."
  (let (r) (dotimes (_ n) (setq r (symbol-value 'case-fold-search))) (setq selfgate-sink r)))

(defun selfgate-svgl (n)
  "symbol-value of a plain special variable."
  (let (r) (dotimes (_ n) (setq r (symbol-value 'load-path))) (setq selfgate-sink r)))

(defun selfgate-fbcf (n)
  "fboundp of a defined function."
  (let (r) (dotimes (_ n) (setq r (fboundp 'car))) (setq selfgate-sink r)))

(defun selfgate-cbcf (n)
  "current-buffer."
  (let (r) (dotimes (_ n) (setq r (current-buffer))) (setq selfgate-sink r)))

(defun selfgate-ptcf (n)
  "point and point-max in a small buffer."
  (with-temp-buffer
    (insert "abcdefgh") (goto-char 3)
    (let (r) (dotimes (_ n) (setq r (+ (point) (point-max))) (setq r (+ r (char-after)))) (setq selfgate-sink r))))

(defun selfgate-atcf (n)
  "aset on a vector."
  (let ((v (make-vector 4 0)) (r 0)) (dotimes (i n) (aset v 1 i)) (setq selfgate-sink (aref v 1))))

(when (member (getenv "SELFGATE_ROW")
              '("rxcls-word" "rxcls-boundary" "rxcls-symbol" "rxcls-category"
                "rxcls-break" "rxcls-alnum" "rxcls-range" "rxcls-fill-en" "rxcls-fill-ja"))
  (defun selfgate-rxcls-scan (n regexp sample expected)
    (let ((scan
           (byte-compile
            '(lambda (regexp)
               (goto-char (point-min))
               (let ((hits 0))
                 (while (and (not (eobp)) (re-search-forward regexp nil t))
                   (setq hits (1+ hits))
                   (when (= (match-beginning 0) (match-end 0))
                     (forward-char 1)))
                 hits)))))
      (with-temp-buffer
        (dotimes (_ 32) (insert sample))
        (unless (= (funcall scan regexp) expected)
          (error "Unexpected regexp warm-up count for %S" regexp))
        (dotimes (_ n) (setq selfgate-sink (funcall scan regexp)))
        (when (and (> n 0) (/= selfgate-sink expected))
          (error "Unexpected regexp count for %S" regexp))))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-rxcls-word (n)
    (selfgate-rxcls-scan n "\\w+" "日本語の文章 と word 混在\n" 128))

  (defun selfgate-rxcls-boundary (n)
    (selfgate-rxcls-scan n "\\<" "日本語の文章 と word 混在\n" 160))

  (defun selfgate-rxcls-symbol (n)
    (selfgate-rxcls-scan n "\\_<" "日本語の文章 と word 混在\n" 128))

  (defun selfgate-rxcls-category (n)
    (selfgate-rxcls-scan n "\\cj+" "あ語 1 い" 33))

  (defun selfgate-rxcls-break (n)
    (selfgate-rxcls-scan n "\\c|" "あ。字" 96))

  (defun selfgate-rxcls-alnum (n)
    (selfgate-rxcls-scan n "[[:alnum:]]" "Ω あ 1 !" 96))

  (defun selfgate-rxcls-range (n)
    (selfgate-rxcls-scan n "[あ-ん]+" "日本語の文章 と word 混在\n" 64))

  (defun selfgate-rxcls-fill (n sample expected)
    (dotimes (_ n)
      (with-temp-buffer
        (let ((fill-column 30))
          (dotimes (_ 14) (insert sample))
          (goto-char (point-min))
          (fill-region (point-min) (point-max)))
        (unless (= (count-lines (point-min) (point-max)) expected)
          (error "Unexpected fill-region line count"))))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-rxcls-fill-en (n)
    (selfgate-rxcls-fill
     n "The quick brown fox jumps over the lazy dog. This paragraph has enough words to exercise the line breaking code. " 56))

  (defun selfgate-rxcls-fill-ja (n)
    (selfgate-rxcls-fill
     n "日本語の文章を編集するとき、行の途中で改行します。括弧（日本語）や句読点の位置を調べます。" 42)))
(when (member (getenv "SELFGATE_ROW")
              '("call1-bc1" "call1-bc3" "call1-fib"
                "call1-excursion" "call1-unwind" "call1-match-data"
                "call1-current-buffer" "call1-with-current-buffer"
                "call1-restriction" "call1-restriction-narrowed"
                "call1-apply" "call1-advised" "call1-mapcar" "call1-mapc"
                "call1-advised-before" "call1-advised-after" "call1-advised-around"
                "call1-dolist" "call1-seq-do" "call1-cl-loop-list" "call1-tree"))
  (load (expand-file-name "../../../bench/callpath/call1.el"
                          (file-name-directory load-file-name))
        nil t t)
  (defun selfgate-call1-bc1 (n) (call1-gate 'bc1 n))
  (defun selfgate-call1-bc3 (n) (call1-gate 'bc3 n))
  (defun selfgate-call1-fib (n) (call1-gate 'fib n))
  (defun selfgate-call1-excursion (n) (call1-gate 'excursion n))
  (defun selfgate-call1-unwind (n) (call1-gate 'unwind n))
  (defun selfgate-call1-match-data (n) (call1-gate 'match-data n))
  (defun selfgate-call1-current-buffer (n) (call1-gate 'current-buffer n))
  (defun selfgate-call1-with-current-buffer (n) (call1-gate 'with-current-buffer n))
  (defun selfgate-call1-restriction (n) (call1-gate 'restriction n))
  (defun selfgate-call1-restriction-narrowed (n) (call1-gate 'restriction-narrowed n))
  (defun selfgate-call1-apply (n) (call1-gate 'apply n))
  (defun selfgate-call1-advised (n) (call1-gate 'advised n))
  (defun selfgate-call1-mapcar (n) (call1-gate 'mapcar n))
  (defun selfgate-call1-mapc (n) (call1-gate 'mapc n))
  (defun selfgate-call1-tree (n) (call1-gate 'tree n))
  (defun selfgate-call1-advised-before (n) (call1-gate 'advised-before n))
  (defun selfgate-call1-advised-after (n) (call1-gate 'advised-after n))
  (defun selfgate-call1-advised-around (n) (call1-gate 'advised-around n))
  (defun selfgate-call1-dolist (n) (call1-gate 'dolist n))
  (defun selfgate-call1-seq-do (n) (call1-gate 'seq-do n))
  (defun selfgate-call1-cl-loop-list (n) (call1-gate 'cl-loop-list n)))
;; Register these only for their own rows so unrelated workloads keep their setup.
(when (member (getenv "SELFGATE_ROW")
              '("rxstr-replace" "rxstr-split" "rxstr-match"
                "rxstr-match-data" "rxstr-replace-match"))
  (defun selfgate-rxstr-replace (n)
    "Replace whitespace runs in a short string."
    (replace-regexp-in-string "[ \t]+" "-" "a b  c   d e")
    (dotimes (_ n)
      (setq selfgate-sink
            (replace-regexp-in-string "[ \t]+" "-" "a b  c   d e")))
    (unless (or (= n 0) (equal selfgate-sink "a-b-c-d-e"))
      (error "Unexpected regexp replacement"))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-rxstr-split (n)
    "Split a short string on a regexp matching whitespace runs."
    (split-string "a b  c   d e" "[ ]+")
    (dotimes (_ n)
      (setq selfgate-sink (split-string "a b  c   d e" "[ ]+")))
    (unless (or (= n 0) (equal selfgate-sink '("a" "b" "c" "d" "e")))
      (error "Unexpected regexp split"))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-rxstr-match (n)
    "Extract a capture from a propertized string."
    (let ((source (propertize "ab cd" 'face 'bold)))
      (string-match "\\([a-z]+\\)" source 1)
      (dotimes (_ n)
        (setq selfgate-sink (match-string 1 source))))
    (unless (or (= n 0)
                (equal-including-properties selfgate-sink (propertize "b" 'face 'bold)))
      (error "Unexpected match-string result"))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-rxstr-match-data (n)
    "Save and restore one pair of string match registers."
    (string-match "[ ]+" "a  b")
    (dotimes (_ n)
      (set-match-data (match-data) t))
    (unless (equal (match-data) '(1 3))
      (error "Unexpected match-data after restore"))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-rxstr-replace-match (n)
    "Replace a string match with case adjustment and expansion enabled."
    (string-match "[ ]+" "a  b")
    (dotimes (_ n)
      (setq selfgate-sink (replace-match "-" nil nil "a  b")))
    (unless (or (= n 0) (equal selfgate-sink "a-b"))
      (error "Unexpected replace-match result"))
    (princ "IR-ROW-COMPLETE\n")))
(defun selfgate-orgline-positions (n)
  "Query the start and end of the next short line through a byte-compiled caller."
  (with-temp-buffer
    (insert "heading\nA short body line.\nnext heading\n")
    (goto-char 16)
    (let ((query (byte-compile '(lambda ()
                                  (cons (line-beginning-position 2)
                                        (line-end-position 2))))))
      (unless (equal (funcall query) '(28 . 40))
        (error "Unexpected line boundaries"))
      (dotimes (_ n) (setq selfgate-sink (funcall query))))
    (princ "IR-ROW-COMPLETE\n")))


(defun selfgate-orgline-substitute (n)
  "Run the three global-map substitutions performed by org-agenda."
  (dotimes (_ n)
    (let ((map (make-sparse-keymap)))
      (substitute-key-definition #'undo #'org-agenda-undo map global-map)
      (substitute-key-definition #'next-line #'org-agenda-next-line map global-map)
      (substitute-key-definition #'previous-line #'org-agenda-previous-line map global-map)
      (unless (and (eq (lookup-key map [24 117]) 'org-agenda-undo)
                   (eq (lookup-key map [14]) 'org-agenda-next-line)
                   (eq (lookup-key map [16]) 'org-agenda-previous-line))
        (error "Unexpected Org key substitutions"))))
  (princ "IR-ROW-COMPLETE\n"))
;; Scope the definitions to these rows so their registration does not change
;; the startup of unrelated rows.
(when (member (getenv "SELFGATE_ROW")
              '("prim1-ash-right" "prim1-ash-left" "prim1-logand"
                "prim1-logior" "prim1-logxor" "prim1-lognot"
                "prim1-logcount" "prim1-lsh"
                "prim1-ptr-read" "prim1-ptr-aref" "prim1-ptr-substring"
                "prim1-ptr-search" "prim1-concat-aref"
                "prim1-concat-substring" "prim1-concat-search"))
  (defun selfgate-prim1-bit (n form expected)
    (let ((loop (byte-compile
                 `(lambda (count a)
                    (let ((i 0) result)
                      (while (< i count)
                        (setq result ,form i (1+ i)))
                      result)))))
      (unless (eql (funcall loop 9 170) expected)
        (error "Unexpected prim1 bit result for %S" form))
      (setq selfgate-sink (funcall loop n 170))))

  (defun selfgate-prim1-ash-right (n)
    (selfgate-prim1-bit n '(ash i -3) 1))
  (defun selfgate-prim1-ash-left (n)
    (selfgate-prim1-bit n '(ash i 3) 64))
  (defun selfgate-prim1-logand (n)
    (selfgate-prim1-bit n '(logand i 255) 8))
  (defun selfgate-prim1-logior (n)
    (selfgate-prim1-bit n '(logior a i) 170))
  (defun selfgate-prim1-logxor (n)
    (selfgate-prim1-bit n '(logxor a i) 162))
  (defun selfgate-prim1-lognot (n)
    (selfgate-prim1-bit n '(lognot i) -9))
  (defun selfgate-prim1-logcount (n)
    (selfgate-prim1-bit n '(logcount i) 1))
  (defun selfgate-prim1-lsh (n)
    (selfgate-prim1-bit n '(lsh i 3) 64))

  (defun selfgate-prim1-bytes (n ptr-input form expected)
    (let* ((size 1000000)
           (source (make-string size ?a))
           (address (alloc-bytes size 8))
           (loop (byte-compile
                  `(lambda (count address size input)
                     (let ((i 0) result)
                       (while (< i count)
                         (setq result ,form i (1+ i)))
                       result)))))
      (aset source 21 0)
      (aset source (1- size) ?z)
      (unless (= (ptr-write-bytes address source) size)
        (error "Could not write prim1 fixture"))
      (let* ((input (if ptr-input (ptr-read-bytes address size) (concat source)))
             (answer (if (eq expected 'source) source expected)))
        (unless (equal (funcall loop 1 address size input) answer)
          (error "Unexpected prim1 string result for %S" form))
        (setq selfgate-sink (funcall loop n address size input)))))

  (defun selfgate-prim1-ptr-read (n)
    (selfgate-prim1-bytes n nil '(ptr-read-bytes address size) 'source))
  (defun selfgate-prim1-ptr-aref (n)
    (selfgate-prim1-bytes n t '(aref input 21) 0))
  (defun selfgate-prim1-ptr-substring (n)
    (selfgate-prim1-bytes n t '(substring input 20 23) "a\0a"))
  (defun selfgate-prim1-ptr-search (n)
    (selfgate-prim1-bytes n t '(string-search "az" input) 999998))
  (defun selfgate-prim1-concat-aref (n)
    (selfgate-prim1-bytes n nil '(aref input 21) 0))
  (defun selfgate-prim1-concat-substring (n)
    (selfgate-prim1-bytes n nil '(substring input 20 23) "a\0a"))
  (defun selfgate-prim1-concat-search (n)
    (selfgate-prim1-bytes n nil '(string-search "az" input) 999998)))
;; Only the syntax-motion cohort loads its benchmark and compiles its loop.
(when (let ((row (getenv "SELFGATE_ROW")))
        (and row (string-prefix-p "sexp1-" row)))
  (load (expand-file-name "../../../bench/sexp1-census.el"
                          (file-name-directory load-file-name))
        nil t t)
  (let* ((name (getenv "SELFGATE_ROW"))
         (mode (if (string= (substring name 6 8) "el")
                   'emacs-lisp-mode
                 'text-mode))
         (row (intern (substring name 9))))
    (fset (intern (concat "selfgate-" name))
          (lambda (n)
            (selfgate-syntax-motion-run mode row n)
            (princ "IR-ROW-COMPLETE\n")))))
;; Load the checked byte-compiled command loops only for these rows.  Other
;; rows keep their existing startup and function-registration sequence.
(when (member (getenv "SELFGATE_ROW")
              '("type1-insert-fundamental" "type1-insert-elisp"
                "type1-direct-insert-fundamental" "type1-direct-insert-elisp"
                "type1-kill-yank-fundamental" "type1-kill-yank-elisp"))
  (setq-default lexical-binding t)
  (load (expand-file-name "type1-probe.el"
                          (file-name-directory load-file-name)) nil t t)
  (fset 'type1-loop (byte-compile (symbol-function 'type1-loop)))
  (when (member (getenv "SELFGATE_ROW")
                '("type1-direct-insert-fundamental" "type1-direct-insert-elisp"))
    (fset 'type1-direct-insert (byte-compile (symbol-function 'type1-direct-insert))))

  (defun selfgate-type1-edit (n mode command)
    (type1-sample mode 'command-execute command n t)
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-type1-insert-fundamental (n)
    (selfgate-type1-edit n 'fundamental-mode 'self-insert-command))

  (defun selfgate-type1-insert-elisp (n)
    (selfgate-type1-edit n 'emacs-lisp-mode 'self-insert-command))

  (defun selfgate-type1-direct-insert (n mode)
    (type1-sample mode #'type1-direct-insert 'self-insert-command n t)
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-type1-direct-insert-fundamental (n)
    (selfgate-type1-direct-insert n 'fundamental-mode))

  (defun selfgate-type1-direct-insert-elisp (n)
    (selfgate-type1-direct-insert n 'emacs-lisp-mode))

  (defun selfgate-type1-kill-yank-fundamental (n)
    (selfgate-type1-edit n 'fundamental-mode 'kill-yank))

  (defun selfgate-type1-kill-yank-elisp (n)
    (selfgate-type1-edit n 'emacs-lisp-mode 'kill-yank)))
;; Load the hash/sort fixtures only in their own processes.
(when (member (getenv "SELFGATE_ROW")
              '("hs1-hash" "hs1-sort" "hs1-lines"))
  (defun selfgate-hs1-hash (n)
    "Insert and look up N distinct fixnums in a pre-sized eql table."
    (let* ((table (make-hash-table :test 'eql :size 10000))
           (run (byte-compile
                 '(lambda (table n)
                    (let ((sum 0))
                      (dotimes (i n)
                        (puthash i i table)
                        (setq sum (+ sum (gethash i table))))
                      sum))))
           (sum (funcall run table n)))
      (unless (and (= (hash-table-count table) n)
                   (= sum (/ (* n (1- n)) 2)))
        (error "Incorrect hash table count or contents")))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-hs1-sort-input (n)
    (let (input)
      (dotimes (i n input)
        (push (% (+ (* i 7919) 104729) n) input))))

  (defun selfgate-hs1-sort (n)
    "Sort N lists of 10000 permuted integers through a byte-compiled caller."
    (let* ((input (selfgate-hs1-sort-input 10000))
           (expected (number-sequence 0 9999))
           (run (byte-compile '(lambda (xs) (sort (copy-sequence xs) #'<))))
           (result expected))
      (dotimes (_ n) (setq result (funcall run input)))
      (unless (equal result expected)
        (error "Incorrect numeric sort")))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-hs1-lines (n)
    "Sort N buffers of 1000 permuted lines through a byte-compiled caller."
    (require 'sort)
    (let* ((line (lambda (i) (format "%05d\n" i)))
           (input (mapconcat line (selfgate-hs1-sort-input 1000) ""))
           (expected (mapconcat line (number-sequence 0 999) ""))
           (run (byte-compile '(lambda () (sort-lines nil (point-min) (point-max)))))
           (result expected))
      (with-temp-buffer
        (dotimes (_ n)
          (erase-buffer)
          (insert input)
          (funcall run))
        (when (> n 0) (setq result (buffer-string))))
      (unless (string= result expected)
        (error "Incorrect sort-lines result")))
    (princ "IR-ROW-COMPLETE\n")))

(when (equal (getenv "SELFGATE_ROW") "hs1-rem")
  (defun selfgate-hs1-rem (n)
    "Remove N fixnums from a populated eql table in a byte-compiled loop."
    (let ((table (make-hash-table :test 'eql :size 10000))
          (fill (byte-compile '(lambda (table)
                                 (dotimes (i 10000) (puthash i i table)))))
          (run (byte-compile '(lambda (table n)
                                (dotimes (i n) (remhash i table))))))
      (funcall fill table)
      (funcall run table n)
      (unless (and (= (hash-table-count table) (- 10000 n))
                   (eq (gethash 0 table 'missing) (if (> n 0) 'missing 0)))
        (error "Incorrect removal result")))
    (princ "IR-ROW-COMPLETE\n")))

;; Keep this init fixture out of the registration state of other rows.
(when (equal (getenv "SELFGATE_ROW") "valrep-init")
  (defun selfgate-valrep-init (n)
    "Load one isolated source init and a fixed set of stock libraries."
    (dotimes (_ n)
      (let ((initial-scratch-message nil)
            (default-frame-alist nil)
            (inhibit-message t))
        (load (expand-file-name
               "apps/nemacs-next/fixtures/init-smoke/early-init.el") nil t t)
        (load (expand-file-name
               "apps/nemacs-next/fixtures/init-smoke/init.el") nil t t)
        (require 'savehist)
        (require 'recentf)
        (require 'org)
        (unless (and (equal initial-scratch-message "fixture scratch message\n")
                     (equal (assq 'tool-bar-lines default-frame-alist)
                            '(tool-bar-lines . 0)))
          (error "Unexpected init fixture result"))))
    (princ "IR-ROW-COMPLETE\n")))


;; The Flock1 fixtures and byte-compiled callers are shared with the timing probe.
(when (member (getenv "SELFGATE_ROW")
              '("flock-font" "flock-comment" "flock-indent" "flock-org"))
  (load (expand-file-name "flock1-workloads.el" (file-name-directory load-file-name))
        nil t t))

(defun selfgate-flock-font (n)
  (selfgate-flock-workload 'font n)
  (princ "IR-ROW-COMPLETE\n"))

(defun selfgate-flock-comment (n)
  (selfgate-flock-workload 'comment n)
  (princ "IR-ROW-COMPLETE\n"))

(defun selfgate-flock-indent (n)
  (selfgate-flock-workload 'indent n)
  (princ "IR-ROW-COMPLETE\n"))

(defun selfgate-flock-org (n)
  (selfgate-flock-workload 'org n)
  (princ "IR-ROW-COMPLETE\n"))

(when (string-prefix-p "natcall-" (or (getenv "SELFGATE_ROW") ""))
  (load (expand-file-name "ir-natcall-workload.el"
                          (file-name-directory load-file-name)) nil t t)
  (let* ((row (intern (substring (getenv "SELFGATE_ROW") (length "natcall-"))))
         (arguments (cdr (assq row (natcall-census-rows))))
         function)
    ;; Compile and validate the exact tier before entering the measured window.
    (natcall-census-initialize 'native)
    (setq function (natcall-census-compile row 'native))
    (natcall-census-check row 1 (apply function 1 arguments))
    (defalias (intern (concat "selfgate-" (getenv "SELFGATE_ROW")))
      (lambda (n)
        (let ((natcall-special 23) result)
          (pcf-ir-request 0)
          (setq result (apply function n arguments))
          (pcf-ir-request 1)
          (when (> n 0)
            (natcall-census-check row n result))
          (princ "IR-ROW-COMPLETE\n"))))))

;; Keep these definitions out of unrelated rows' load and FX registration.
(when (member (getenv "SELFGATE_ROW")
              '("undo2-plain" "undo2-undo" "undo2-hook" "undo2-properties" "undo2-font-lock"))
  (defvar selfgate-undo2-changes 0)

  (defun selfgate--undo2 (n undo hook properties fontify)
    "Check N insert/delete pairs with the given edit features.
Return the elapsed seconds for the byte-compiled loop, excluding setup
and validation.  Fontification is done once before the loop; font-lock
and syntax invalidation then run on each edit."
    (let ((step (byte-compile
                 (lambda (count)
                   (dotimes (_ count)
                     (insert "x")
                     (delete-char -1)))))
          (selfgate-undo2-changes 0))
      (with-temp-buffer
        (when fontify (emacs-lisp-mode))
        (insert "(message \"hi\")\n")
        (when properties
          (put-text-property 2 9 'face 'bold))
        (when fontify
          ;; The public mode command skips initialization in batch.
          (require 'font-lock)
          (setq-local font-lock-mode t)
          (font-lock-mode-internal t)
          (font-lock-ensure)
          (syntax-ppss (point-max))
          (unless (and (memq 'syntax-ppss-flush-cache before-change-functions)
                       (memq 'jit-lock-after-change after-change-functions)
                       (get-text-property 11 'face))
            (error "Font Lock did not install change hooks")))
        (goto-char 5)
        (when hook
          (add-hook 'before-change-functions
                    (byte-compile
                     (lambda (_beg _end)
                       (setq selfgate-undo2-changes (1+ selfgate-undo2-changes))))
                    nil t))
        (if undo (buffer-enable-undo) (buffer-disable-undo))
        (set-buffer-modified-p nil)
        (let* ((start (float-time))
               (_ (funcall step n))
               (seconds (- (float-time) start)))
          (unless (and (= (point) 5)
                       (equal (buffer-substring-no-properties (point-min) (point-max))
                              "(message \"hi\")\n")
                       (if undo
                           (if (= n 0)
                               (null buffer-undo-list)
                             (equal (car buffer-undo-list) '("x" . -5)))
                         (eq buffer-undo-list t))
                       (= selfgate-undo2-changes (if hook (* 2 n) 0))
                       (or (not properties) (eq (get-text-property 5 'face) 'bold))
                       (or (= n 0) (buffer-modified-p)))
            (error "Unexpected edit result"))
          (princ "IR-ROW-COMPLETE\n")
          seconds))))

  (defun selfgate-undo2-plain (n)
    "Check N plain insert/delete pairs."
    (selfgate--undo2 n nil nil nil nil))

  (defun selfgate-undo2-undo (n)
    "Check N insert/delete pairs with undo recording."
    (selfgate--undo2 n t nil nil nil))

  (defun selfgate-undo2-hook (n)
    "Check N insert/delete pairs with a local before-change hook."
    (selfgate--undo2 n nil t nil nil))

  (defun selfgate-undo2-properties (n)
    "Check N insert/delete pairs inside a face interval with undo and a hook."
    (selfgate--undo2 n t t t nil))

  (defun selfgate-undo2-font-lock (n)
    "Check N insert/delete pairs in a fontified Emacs Lisp buffer with undo."
    (selfgate--undo2 n t nil nil t)))

(when (member (getenv "SELFGATE_ROW")
              '("replm-literal" "replm-regexp" "replm-case" "bufmodp"
                "flush-lines-el"))
  (defun selfgate-replm--elisp-hooks ()
    (emacs-lisp-mode)
    ;; Batch mode skips the normal Font Lock initialization.
    (require 'font-lock)
    (setq-local font-lock-mode t)
    (font-lock-mode-internal t)
    (syntax-ppss (point-max))
    (unless (and (memq 'syntax-ppss-flush-cache before-change-functions)
                 (memq 'jit-lock-after-change after-change-functions))
      (error "Emacs Lisp change hooks are missing")))

  (defun selfgate-replm--subr (n operation size end)
    (with-temp-buffer
      (insert-file-contents "vendor/emacs-lisp/subr.el")
      (selfgate-replm--elisp-hooks)
      (buffer-enable-undo)
      (goto-char (point-min))
      (when (> n 0)
        (funcall operation)
        (unless (and (= (buffer-size) size) (= (point) end))
          (error "Unexpected replacement result in subr.el"))))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-replm-literal (n)
    (selfgate-replm--subr
     n (byte-compile (lambda ()
                       (while (search-forward "the" nil t)
                         (replace-match "THE" t t))))
     338195 337575))

  (defun selfgate-replm-case (n)
    (selfgate-replm--subr
     n (byte-compile (lambda ()
                       (while (search-forward "the" nil t)
                         (replace-match "a" nil t))))
     334171 333551))

  (defun selfgate-replm-regexp (n)
    (with-temp-buffer
      (fundamental-mode)
      (insert (mapconcat #'identity (make-list 1000 "cat dog ") ""))
      (buffer-enable-undo)
      (goto-char (point-min))
      (funcall
       (byte-compile (lambda (count)
                       (dotimes (_ count)
                         (re-search-forward "cat\\|dog")
                         (replace-match "pet" t t))))
       n)
      (when (> n 0)
        (unless (and (= (point) 8000)
                     (equal (buffer-substring-no-properties 1 9) "pet pet "))
          (error "Unexpected regexp replacement result"))))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-bufmodp (n)
    (with-temp-buffer
      (insert "modified")
      (selfgate-replm--elisp-hooks)
      (buffer-enable-undo)
      (let ((modified
             (funcall
              (byte-compile (lambda (count)
                              (let (result)
                                (dotimes (_ count)
                                  (setq result (buffer-modified-p)))
                                result)))
              n)))
        (when (and (> n 0) (not modified))
          (error "Modified buffer reported as unmodified"))))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-flush-lines-el (n)
    (selfgate-replm--subr
     n (lambda () (flush-lines "^;;" (point-min) (point-max)))
     329211 1)))

(when (member (getenv "SELFGATE_ROW") '("gbpos-jump" "sort-lines-el"))
  (defun selfgate-gbpos--text ()
    "Many ASCII lines and one multibyte character near the end."
    (dotimes (i 6000)
      (insert (format "%05d a line of plain text, number %d\n" (% (* i 7919) 6007) i)))
    (goto-char (- (point-max) 4000))
    (insert (string 12354))
    (goto-char (point-min)))

  (defun selfgate-gbpos-jump (n)
    "Read a short substring at N scattered places before the character."
    (with-temp-buffer
      (selfgate-gbpos--text)
      (let ((p 1))
        (dotimes (_ n)
          (setq p (1+ (% (+ p 87011) 200000)))
          (buffer-substring-no-properties p (+ p 8)))))
    (princ "IR-ROW-COMPLETE\n"))

  (defun selfgate-sort-lines-el (n)
    "Sort N lines in a buffer that holds one multibyte character."
    (with-temp-buffer
      (selfgate-gbpos--text)
      (when (> n 0)
        (forward-line n)
        (sort-lines nil (point-min) (point))
        (goto-char (point-min))
        (unless (looking-at-p "00000 ") (error "Not sorted"))))
    (princ "IR-ROW-COMPLETE\n")))

;; replrange: replace-match in a buffer with an undo list and no hooks.
(when (equal (getenv "SELFGATE_ROW") "replace-range")
  (defun selfgate-replace-range (n)
    "Search and replace \"the\" on N lines."
    (with-temp-buffer
      (buffer-enable-undo)
      (dotimes (_ 3000) (insert "over the hill and far away\n"))
      (goto-char (point-min))
      (let ((case-fold-search nil))
        (while (and (> n 0) (search-forward "the" nil t))
          (replace-match "THE" t t)
          (setq n (1- n))))
      (unless (= n 0) (error "Too few matches")))
    (princ "IR-ROW-COMPLETE\n")))

(when (equal (getenv "SELFGATE_ROW") "fill-paragraphs")
  (defun selfgate-fill-paragraphs (n)
    "Fill N paragraphs of six lines; the searches in it are bounded by markers."
    (with-temp-buffer
      (text-mode)
      (dotimes (_ n)
        (dotimes (_ 6)
          (insert "over the hill and far away the quick brown fox jumps over it.  Then\n"))
        (insert "\n"))
      (fill-region (point-min) (point-max))
      (unless (= (% (count-lines (point-min) (point-max)) (max n 1)) 0) (error "Not filled")))
    (princ "IR-ROW-COMPLETE\n")))

(defun selfgate-first-odd-write (n)
  "Make the first write of a buffer with \"coding\" and a non-ASCII character.
The count is 1: the row is what one fresh session pays.  Nothing here may
read a charset map before the write."
  (let ((file (make-temp-file "selfgate-odd")))
    (with-temp-buffer
      (insert "coding " (string #xa1) "\n")
      (setq buffer-file-coding-system 'utf-8-unix)
      (dotimes (_ n) (write-region (point-min) (point-max) file nil 'quiet)))
    (delete-file file)
    (princ "IR-ROW-COMPLETE\n")))
