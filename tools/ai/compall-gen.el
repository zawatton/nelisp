;;; compall-gen.el --- generate the native row table from a dynamic profile  -*- lexical-binding: t; -*-
;; usage (repository root): COMPALL_OUT=lisp/nelisp-fxir-native-data.el BINARY --load tools/ai/compall-gen.el
;; Optional: COMPALL_PIN (default tools/ai/compall2-pin.txt), COMPALL_SELECT (default
;; tools/ai/compall2-select.txt), COMPALL_MAX_ROWS (default `compall-gen-max-rows'),
;; COMPALL_MAX_IR (default `compall-gen-max-ir'), COMPALL_REFRESH=FILE
;; (refresh only those names, preserving the other rows in COMPALL_OUT),
;; COMPALL_EXCLUDE=FILE (default
;; tools/ai/compall2-exclude.txt, one "NAME REASON"
;; per line: functions left out, e.g. the native-row census's STALE names).
;;
;; The formal build uses two passes. From the repository root:
;;   ulimit -v 8388608
;;   make standalone-reader-dynamic
;;   (COMPALL_OUT=target/compall-boot.el timeout 420 \
;;     target/nelisp-dynamic --load tools/ai/compall-gen.el)
;;   make -f mk/emacs-lib.mk bake-runtime-dump NELISP_ROOT=. \
;;     NELISP_BIN="$PWD/target/nelisp-dynamic" EMACS="emacs-31.1 --batch"
;;   (COMPALL_BASE_ROWS=target/compall-boot.el \
;;     COMPALL_PIN=tools/ai/compall-baked-pin.txt COMPALL_SELECT=/dev/null timeout 420 \
;;     target/nelisp-dynamic --cold-load-from build/nemacs-runtime.dump --eval \
;;     '(progn (nemacs-runtime-dump-reinit) (load (expand-file-name "tools/ai/compall-gen.el") nil t t))')
;;   # Owner decision (2026-12-14): 195,000 more metadata bytes.
;;   NELISP_READER_DYNAMIC=1 COMPALL2_META_CEILING=2456797 \
;;     emacs-31.1 -Q --batch -L lisp -L src -L scripts -l tools/ai/compall2-unit.el
;; Require META-FIT yes, then:
;;   make standalone-reader-dynamic
;;   make -f mk/emacs-lib.mk bake-runtime-dump bake-terminal-runtime-dump NELISP_ROOT=. \
;;     NELISP_BIN="$PWD/target/nelisp-dynamic" EMACS="emacs-31.1 --batch"
;; The first dump is only the input to harvesting package and vendor owners.
;;
;; BINARY must be built from the same sources (the fx compiler and the prelude macros
;; decide the fxir; the host GNU Emacs does not reproduce them).  The candidates are
;; the names of COMPALL_PIN (the rows earlier lanes harvested, kept) and then those of
;; COMPALL_SELECT in its order: the prelude functions ranked by a dynamic profile of
;; the survey rows (tools/ai/compall2-prof.el, tools/ai/compall2-rank.py: executed
;; calls x per-call cost).  A candidate is compiled again (`nelisp-fxir-recompile', the
;; compile the install pass repeats at boot) and gets a row
;; (NAME ID NLOCALS CALLEES IR (MIN MAX REST)) when it is eligible:
;;   - its fx record is an ordinary one (not a string intrinsic or literal record);
;;   - the recompile gives the live record's code (else: recompile-differs);
;;   - an elective row's printed fxir is at most COMPALL_MAX_IR characters
;;     (else: ir-size N); an existing pinned native artifact row retains its
;;     tier across macro growth, subject to the fixed metadata ceiling;
;;   - it is not part of the machinery that converts and checks rows: the fx compiler
;;     (nelisp--fx-*) and the byte-code JIT's dispatcher (lisp/nelisp-bytecode-jit.el),
;;     which the install pass and tools/ai/native-row-census.sh run while they convert
;;     or redefine a row's function;
;;   - its source definition agrees with the image (else: source-differs).
;;     For a baked closure, only the provider recorded in load-history is
;;     checked. Without source for that provider, use the image's closure;
;;   - it is not listed in COMPALL_EXCLUDE;
;;   - it fits the metadata budget COMPALL_META_BUDGET (candidates in order, pinned
;;     ones free, each costing `compall-gen--meta-cost'): the rows' unit
;;     (fxir-native.o) adds symbols and relocations to the build's active-unit metadata,
;;     checked against the lane's FXIR metadata budget and the prelink readers'
;;     32 MiB serialized unit limit by tools/ai/compall2-unit.el before a build.
;; A byte-code function of the image (adopted by the build's byte-code pass) is compiled
;; from its source definition when it has exactly one (defined under a probe name); its
;; row makes the byte-code pass keep it as source (scripts/nelisp-prelude-bytecode.el),
;; as GNU loads a function's native code instead of its byte code.
;; Ids are `compall-gen-id-base' plus the rank of the name among the selected names in
;; `string<' order: no id is assigned by hand, and regenerating after a source change
;; renumbers deterministically.  Prints "GEN NAME ok ID", "GEN NAME skip REASON" and a
;; final "compall-gen: rows=N skipped=M".
(defun compall-gen--fn (f)
  "F as the list (closure ENV ARGS . BODY) when F is an interpreted closure.
Closures are their own heap type since 02a1dccef; the fx machinery reads the
wrapped list, so the generator does too."
  (when (and (symbolp f) f)
    (setq f (indirect-function f)))
  (if (and (fboundp 'nelisp--closure-p) (nelisp--closure-p f) (not (consp f)))
      (nelisp--closure-cons f)
    f))
(defvar compall-gen--boot-names
  (let ((names nil))
    (mapatoms (lambda (s) (when (and (fboundp s)
                                     (or (eq (car-safe (compall-gen--fn (symbol-function s))) 'closure)
                                         ;; Capture source objects before the
                                         ;; shared provider loads its own defs.
                                         (and (fboundp 'interpreted-function-p)
                                              (interpreted-function-p (symbol-function s)))
                                         (byte-code-function-p (symbol-function s))))
                            (push s names))))
    names)
  "The image's closures and byte-code functions before this tool loads anything (the tool's own are not rows).")
(defvar compall-gen--image-load-history load-history
  "Provider history before the harvest tool loads its own dependencies.")
(load (expand-file-name "test/nelisp-fxir-eval.el") nil t)
;; Shared function-information provider, resolved like the load above.
(unless (fboundp 'nelisp-function--source-parts)
  (load (expand-file-name "lisp/nelisp-function-info.el") nil t))

(defconst compall-gen-id-base 4096
  "First generated row id: above the fx corpus rows (1000-2135,
lisp/nelisp-fxir-native-corpus-data.el) and the ids lanes harvested by hand.")
(defconst compall-gen-max-ir 10000
  "Largest printed fxir (characters) given a row; see the commentary.")
(defconst compall-gen-max-rows 2000
  "Most rows generated.")
(defconst compall-gen-meta-budget 675000
  "Estimated active-unit metadata bytes the selected (not pinned) rows may add.
The late-binding rows share runtime calls inside fxir-native.o. Validate
the actual metadata with tools/ai/compall2-unit.el.")
(defun compall-gen--meta-cost (row)
  "Estimated metadata bytes of ROW: a symbol and its fixed relocations (about 600
bytes) plus about 100 per call node (the call-out's relocations).  Fitted on a
207-row trial: 414 KB for 2,901 call nodes."
  (+ 600 (* 100 (length (nth 3 row)))))

(defun compall-gen--name-list (file)
  "Symbols named one per line in FILE (the first word of each line); nil if FILE is unreadable."
  (when (and file (file-readable-p file))
    (with-temp-buffer
      (insert-file-contents file)
      (let ((out nil))
        (dolist (l (split-string (buffer-string) "\n" t))
          (let ((w (car (split-string l " " t))))
            (when (and w (not (string-prefix-p "#" w))) (push (intern w) out))))
        (nreverse out)))))

;; A function replaced by a C-level builtin has no closure left to compile, so
;; its row leaves the table.  Such a removal must be declared, one per line, in
;; tools/ai/compall-retired-rows.txt as "FUNCTION BUILTIN reason", and the
;; running image must agree: FUNCTION holds the very object BUILTIN holds, and
;; that object is a real builtin rather than a closure marked as a primitive.
;; "-" for BUILTIN declares a deleted function: it must be void in the image.
;; "byte" declares a function which the dump byte-compiles
;; (tools/ai/dump-bytecode-functions.txt): it must be byte code in the image.
(defconst compall-gen-retired-rows-file "tools/ai/compall-retired-rows.txt")

(defun compall-gen--retired-ok-p (name kind)
  "Non-nil when the image agrees with the retired-row entry NAME KIND."
  (cond ((eq kind '-) (not (fboundp name)))
        ((eq kind 'byte) (and (fboundp name)
                              (byte-code-function-p (symbol-function name))))
        (t (and (fboundp name) (fboundp kind)
                (eq (symbol-function name) (symbol-function kind))
                (subrp (symbol-function name))
                (not (and (fboundp 'nelisp--closure-p)
                          (nelisp--closure-p (symbol-function name))))))))

(defun compall-gen--retired-names (file)
  "Functions of the retired-row list FILE, each verified against the image.
The error names every entry which the image contradicts, not only the first."
  (let ((out nil) (bad nil))
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (dolist (line (split-string (buffer-string) "\n" t))
          (unless (string-prefix-p "#" line)
            (let ((words (split-string line " " t)))
              (unless (nth 2 words)
                (error "Invalid retired native row line: %s" line))
              (let ((name (intern (car words)))
                    (kind (intern (nth 1 words))))
                (if (compall-gen--retired-ok-p name kind)
                    (push name out)
                  (push (format "%s is not %s" name
                                (cond ((eq kind '-) "void")
                                      ((eq kind 'byte) "byte code")
                                      (t (format "the builtin %s" kind))))
                        bad))))))))
    (when bad
      (error "Retired native rows contradict the image: %s"
             (mapconcat #'identity (nreverse bad) "; ")))
    out))

(defun compall-gen--require-previous-rows (file rows &optional retired)
  "Fail before publication if ROWS would drop a native row from FILE.
RETIRED names the rows that may go."
  (let* ((declaration (assq 'defconst (compall-gen--read-forms file)))
         (previous (cadr (nth 2 declaration)))
         (missing nil))
    (unless (eq (nth 1 declaration) 'nelisp-fxir-native-data)
      (error "Invalid previous native row table: %s" file))
    (dolist (row previous)
      (unless (or (assq (car row) rows) (memq (car row) retired))
        (push (car row) missing)))
    (when missing
      (error "Previous native rows would be dropped: %S" (nreverse missing)))))

(defun compall-gen--read-forms (file)
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let ((forms nil) (form t))
      (while (setq form (condition-case nil (read (current-buffer)) (end-of-file nil)))
        (push form forms))
      (nreverse forms))))
(defun compall-gen--defuns (form tbl file)
  (cond ((not (consp form)) nil)
        ((and (eq (car form) 'defun) (symbolp (nth 1 form)))
         (puthash (nth 1 form) (cons (cons file form) (gethash (nth 1 form) tbl)) tbl))
        ((memq (car form) '(unless when progn eval-and-compile if))
         (dolist (f (cdr form)) (compall-gen--defuns f tbl file)))))
(defun compall-gen--embedded (form tbl file)
  (when (consp form)
    (let ((l form) (run nil))
      (while (consp l)
        (let ((x (car l)))
          (cond ((stringp x) (push x run))
                (t (compall-gen--embedded-flush run tbl file) (setq run nil)
                   (when (consp x) (compall-gen--embedded x tbl file)))))
        (setq l (cdr l)))
      (compall-gen--embedded-flush run tbl file))))
(defun compall-gen--embedded-flush (run tbl file)
  (when run
    (let ((text (apply #'concat (reverse run))) (pos 0))
      (while (string-match "(defun \\([^ \n()]+\\) " text pos)
        (let ((start (match-beginning 0)))
          (setq pos (match-end 0))
          (let ((form (condition-case nil (car (read-from-string text start)) (error nil))))
            (when (and (eq (car-safe form) 'defun) (symbolp (nth 1 form)))
              (puthash (nth 1 form) (cons (cons file form) (gethash (nth 1 form) tbl)) tbl))))))))
(defun compall-gen--vendor-sources ()
  "NAME -> (FILE . DEFUN) entries from staged and selected baked GNU sources.
Used in the closure source check and to reconstruct the providers in
`compall-gen--vendor-source-probes'."
  (let ((tbl (make-hash-table :test 'eq)))
    (dolist (file (append (when (file-directory-p "vendor/staged-emacs-lisp")
                           (directory-files "vendor/staged-emacs-lisp" t "\\.el\\'"))
                         '("vendor/emacs-lisp/emacs-lisp/regexp-opt.el"
                           "vendor/emacs-lisp/emacs-lisp/rx.el"
                           "vendor/emacs-lisp/emacs-lisp/lisp.el"
                           "vendor/emacs-lisp/emacs-lisp/bytecomp.el"
                           "vendor/emacs-lisp/emacs-lisp/byte-opt.el"
                           "vendor/emacs-lisp/env.el"
                           "vendor/emacs-lisp/font-lock.el"
                           "vendor/emacs-lisp/electric.el")))
      (setq file (expand-file-name file))
      (dolist (form (condition-case nil (compall-gen--read-forms file) (error nil)))
        ;; `define-inline' (cl-macs.el's cl-struct-slot-value) installs the
        ;; defun its expansion holds.
        (when (and (eq (car-safe form) 'define-inline) (fboundp 'define-inline))
          (setq form (condition-case nil (macroexpand-1 form) (error nil))))
        (compall-gen--defuns form tbl file)))
    tbl))
(defun compall-gen--sources (&optional package-bytecode)
  "NAME -> (FILE . DEFUN) entries, the last in file-name order first.
PACKAGE-BYTECODE includes every API package source for reconstructing adopted
bytecode. Closure validation retains its existing source-owner boundary."
  (let ((tbl (make-hash-table :test 'eq)))
    ;; Expand first: the explicit names below repeat files of the package
    ;; directory, and a file read twice counts as two sources.
    (dolist (file (delete-dups (mapcar #'expand-file-name (append (directory-files "lisp" t "\\.el\\'")
                         (directory-files "scripts" t "\\.el\\'")
                         (when package-bytecode
                           (directory-files "packages/emacs-lib-core/src" t "\\.el\\'"))
                         '("packages/emacs-lib-core/src/emacs-buffer-builtins.el"
                           "packages/emacs-lib-core/src/emacs-cc-search-1.el"
                           "packages/emacs-lib-core/src/emacs-cc-command-modes-1.el"
                           "packages/emacs-lib-core/src/emacs-char-table.el"
                           "packages/emacs-lib-core/src/emacs-minibuffer-builtins.el"
                           "packages/emacs-lib-core/src/emacs-completion-quote.el"
                           "packages/emacs-lib-core/src/emacs-stub.el"
                           "packages/emacs-lib-core/src/files-standalone-buffer.el")))))
      (when (and (not (string-match-p "native-data\\|native-corpus" file))
                 (with-temp-buffer (insert-file-contents file) (search-forward "(defun " nil t)))
        (dolist (form (condition-case nil (compall-gen--read-forms file) (error nil)))
          (compall-gen--defuns form tbl file)
          (when (string-match-p "standalone-build" file) (compall-gen--embedded form tbl file)))))
    tbl))
(defun compall-gen--provider-forms (name entries &optional bytecode-mirror)
  "Return source forms in ENTRIES from NAME's baked provider.
BYTECODE-MIRROR admits the bootstrap's repository-relative bytecode paths."
  (let* ((load-history compall-gen--image-load-history)
         (file (and entries (symbol-file name 'defun))))
    (when file
      (setq file (expand-file-name file))
      (when (string-suffix-p ".elc" file)
        (setq file (substring file 0 -1)))
      ;; The bootstrap bytecode tree mirrors repository-relative provider
      ;; paths. Resolve that mirror before comparing with the source census.
      (let ((mirror (string-match "\\.bytecode/" file)))
        (when (and bytecode-mirror mirror
                   (string-prefix-p (expand-file-name "build/") file))
          (setq file (expand-file-name (substring file (+ mirror 10))))))
      (mapcar #'cdr (cl-remove-if-not (lambda (entry) (equal (car entry) file))
                                      entries)))))

(defun compall-gen--expand-setf (x)
  "X with every `setf' form macroexpanded, and nothing else.
The image's boot definitions hold `setf' already expanded (gv's expansion,
with uninterned temporaries), while their other macros stay as written; a
probe defun of the raw source would compile `setf' differently."
  (cond ((not (consp x)) x)
        ((memq (car x) '(quote \`)) x)
        ((eq (car x) 'setf) (compall-gen--expand-setf (macroexpand-1 x)))
        (t (let ((r nil) (c x))
             (while (consp c) (push (compall-gen--expand-setf (car c)) r) (setq c (cdr c)))
             (nconc (nreverse r) c)))))
(defun compall-gen--closure-of (form &optional probe expand-macros dynamic)
  "The closure source defun FORM defines, as `defun' installs it, under a probe
name PROBE (the real name keeps its image definition); nil if not a closure.
With EXPAND-MACROS, reconstruct a provider whose loader expanded its body.
DYNAMIC preserves a dynamic provider's binding discipline, including .elc
functions whose argument descriptor is a list.
The function object is returned unchanged; only validated source
representations are admitted (never byte code or malformed objects)."
  (let ((probe (or probe (make-symbol "compall-gen-probe"))))
    (condition-case nil
        (let* ((args (nth 2 form))
               (body (compall-gen--expand-setf (nthcdr 3 form)))
               (body (if expand-macros (mapcar #'macroexpand-all body) body)))
          (eval (cons 'defun (cons probe (cons args body))) (not dynamic))
          (let* ((fn (symbol-function probe))
                 (parts (nelisp-function--source-parts fn)))
            (and parts
                 (memq (plist-get parts :representation)
                       '(legacy-closure interpreted-function))
                 fn)))
      (error nil))))
(defun compall-gen--fn-part (fn key)
  "KEY (:arglist or :body) of FN's validated source parts, or nil."
  (plist-get (nelisp-function--source-parts fn) key))
(defun compall-gen--fx-record (name fn)
  "Get or compile NAME's fx record for FN's validated source body."
  (let ((parts (nelisp-function--source-parts fn)))
    (when parts
      (let* ((body (plist-get parts :body))
             (rec (gethash body nelisp--fx-table)))
        (unless (vectorp rec)
          ;; The offline harvest can compile now, even if startup left this
          ;; body waiting for more calls. FORCE also retries an old `none'.
          (when (integerp rec)
            (remhash body nelisp--fx-table))
          (ignore-errors (nelisp--fx-register-fn name fn t))
          (setq rec (gethash body nelisp--fx-table)))
        rec))))
(defun compall-gen--rerecord (name fn)
  "Drop the fx record of FN's body and compile NAME again."
  (remhash (plist-get (nelisp-function--source-parts fn) :body) nelisp--fx-table)
  (compall-gen--fx-record name fn))

(defun compall-gen--refresh-compiler-macro-record
 (name fn rec compiled)
  "Refresh REC only for a proven late compiler-macro transition.
GNU bytecomp installs compiler macros after some image functions have
already acquired FX records.  Accept that transition only when recompiling
the same live body without compiler macros reproduces REC exactly; keep
rejecting any other record or source mismatch."
  (when (and (vectorp rec) compiled (nth 2 compiled)
             (not (nelisp-nc--code-same-p (car compiled) (aref rec 0))))
    (let* ((earlier (let ((macroexp-inhibit-compiler-macros t))
                      (ignore-errors (nelisp-fxir-recompile fn))))
           (body (plist-get (nelisp-function--source-parts fn) :body)))
      (when (and body earlier
                 (nelisp-nc--code-same-p (car earlier) (aref rec 0)))
        (remhash body nelisp--fx-table)
        (ignore-errors (nelisp--fx-register-fn name fn t))
        (let ((fresh (gethash body nelisp--fx-table)))
          (if (and (vectorp fresh)
                   (nelisp-nc--code-same-p (car compiled) (aref fresh 0)))
              (progn
                (princ (format "compall-gen: refreshed late compiler macros %s\n" name))
                fresh)
            (puthash body rec nelisp--fx-table)
            nil))))))
(defun compall-gen--gensym-p (x)
  (and (symbolp x) x (not (eq (intern-soft (symbol-name x)) x))))
(defun compall-gen--same-p (a b)
  "`equal', except that uninterned symbols of the same name match and
closures compare by their lists.  A setf expansion makes fresh temporaries
\(gv's `v'), so a probe compile holds different uninterned symbols than the
live one, also inside constant lambdas of the code vector."
  (setq a (compall-gen--fn a) b (compall-gen--fn b))
  (cond ((equal a b) t)
        ((and (compall-gen--gensym-p a) (compall-gen--gensym-p b))
         (string= (symbol-name a) (symbol-name b)))
        ((and (consp a) (consp b))
         (let ((ok t))
           (while (and ok (consp a) (consp b))
             (setq ok (compall-gen--same-p (car a) (car b)) a (cdr a) b (cdr b)))
           (and ok (compall-gen--same-p a b))))
        ((and (vectorp a) (vectorp b) (= (length a) (length b)))
         (let ((i 0) (ok t))
           (while (and ok (< i (length a)))
             (setq ok (compall-gen--same-p (aref a i) (aref b i)) i (1+ i)))
           ok))))
(defun compall-gen--code-same-p (a b)
  "`nelisp-fxir-code-same-p' with `compall-gen--same-p' for the constants."
  (and (= (length a) (length b))
       (let ((i 0) (ok t))
         (while (and ok (< i (length a)))
           (let ((x (aref a i)) (y (aref b i)))
             (setq ok (if (and (vectorp x) (vectorp y) (> (length x) 0) (> (length y) 0))
                          (equal (aref x 0) (aref y 0))
                        (compall-gen--same-p x y))))
           (setq i (1+ i)))
         ok)))
(defun compall-gen--stale-base-names (file)
  "Names whose row in base harvest FILE was made from other code than is live now.
The base pass harvests the bare binary, so its row belongs to the prelude
definition.  Where the image holds another definition of the name, or one
that compiles differently there, the install pass rejects that row and the
function runs on the word VM for the life of the image.  Such names are
harvested again from the live definition, like pinned ones."
  (load (expand-file-name file) nil t t)
  (let ((stale nil))
    (dolist (row nelisp-fxir-native-data)
      (let* ((name (car row))
             (def (and (fboundp name) (symbol-function name)))
             (fn (and def (not (byte-code-function-p def)) (compall-gen--fn def)))
             (rec (and fn (compall-gen--fx-record name fn)))
             (c (and (vectorp rec) (not (memq (aref rec 1) '(-1 -2)))
                     (ignore-errors (nelisp-fxir-recompile fn)))))
        ;; A record compiled before one of its callees or macros existed has
        ;; other code than a compile now.  The image bake replaces it
        ;; (--reconvert-row); do the same, or the harvest skips the name as
        ;; "recompile-differs" and keeps the base row.
        (when (and c (not (nelisp-nc--code-same-p (car c) (aref rec 0))))
          (remhash (plist-get (nelisp-function--source-parts fn) :body)
                   nelisp--fx-table)
          (setq rec (compall-gen--fx-record name fn)))
        (when (and c (nth 2 c)
                   (not (and (equal (nth 2 c) (nth 4 row))
                             (equal (nelisp-fxir-callees (nth 2 c) (car c)) (nth 3 row))
                             (equal (list (aref rec 2) (aref rec 5) (aref rec 6))
                                    (nth 5 row)))))
          (push name stale))))
    (nreverse stale)))

(defun compall-gen--source-same-p (forms ir code args &optional expand-macros live)
  "Non-nil when a source form with ARGS agrees with the image's IR and CODE.
With LIVE, allow identical source bodies and IR even when code constants
for nested lambdas carry different lists of load-time special variables."
  (let ((ok nil))
    (dolist (f forms)
      (unless ok
        (let* ((fn (compall-gen--closure-of
                    f nil expand-macros
                    (and live (not (plist-get (nelisp-function--source-parts live) :lexical-p)))))
               (c (and fn (equal (compall-gen--fn-part fn :arglist) args)
                       (ignore-errors (nelisp-fxir-recompile fn)))))
          (when (and c (compall-gen--same-p (nth 2 c) ir)
                     (or (compall-gen--code-same-p (car c) code)
                         (and live
                              (compall-gen--same-p
                               (compall-gen--fn-part fn :body)
                               (compall-gen--fn-part live :body)))))
            (setq ok t)))))
    ok))

(defun compall-gen--embedded-bytecode-providers ()
  "Names installed as byte code by actual pre-generated boot provider blocks.
The source-only boot does not reconstruct these definitions or their omitted
macros. A source defun found elsewhere therefore cannot make them eligible."
  (let ((names nil))
    (with-temp-buffer
      (insert-file-contents "scripts/nelisp-stdlib-prelude.el")
      (goto-char (point-min))
      (while (re-search-forward "^;;; BEGIN GENERATED \\([^\n]+\\)$" nil t)
        (let* ((block (match-string 1)) (begin (point))
               (end (and (re-search-forward
                          (concat "^;;; END GENERATED " (regexp-quote block) "$") nil t)
                         (match-beginning 0))))
          (unless end (error "Generated provider block has no end: %s" block))
          (let ((text (buffer-substring-no-properties begin end)) (pos 0))
            (cl-labels
                ((walk (form)
                   (when (consp form)
                     (cond
                      ((and (eq (car form) 'fset)
                            (eq (car-safe (nth 1 form)) 'quote)
                            (symbolp (cadr (nth 1 form)))
                            (byte-code-function-p (nth 2 form)))
                       (cl-pushnew (cadr (nth 1 form)) names))
                      ((memq (car form) '(unless when if progn eval-and-compile))
                       (dolist (part (cdr form)) (walk part)))))))
              (condition-case nil
                  (while t
                    (let ((read-result (read-from-string text pos)))
                      (setq pos (cdr read-result))
                      (walk (car read-result))))
                (end-of-file nil)))))))
    (sort names (lambda (a b) (string< (symbol-name a) (symbol-name b))))))

(defvar compall-gen--pinned nil "Names of COMPALL_PIN.")
(defvar compall-gen--stale nil "Names whose base row does not match the live definition.")
(defvar compall-gen--bytecode t
  "Non-nil gives byte-code functions rows (compiled from their source definition).")

(defconst compall-gen--vendor-source-probes
  '(forward-sexp-default-function
    ;; The dump prepares these providers' callback sites as marker lambdas.
    ;; Harvest their exact source just like the other prepared GNU providers.
    minibuffer--double-dollars emacs-completion-quote--double-dollars
    completion--file-name-table
    macroexpand--all-toplevel cl--loop-handle-accum rx--generate-alt
    byte-compile-fdefinition byte-optimize-let-form
    byte-compile-variable-ref byte-compile-out)
  "GNU providers harvested by compiling a fresh closure from source.
This bypasses bytecode or already-prepared FX lambdas in the seed image.")

(defconst compall-gen--expanded-source-owners '(nlre--nat-words-string)
  "Owners whose baked body may contain load-time macro expansions.")

(let* ((out (or (getenv "COMPALL_OUT") "lisp/nelisp-fxir-native-data.el"))
       (max-ir (if (getenv "COMPALL_MAX_IR") (string-to-number (getenv "COMPALL_MAX_IR"))
                 compall-gen-max-ir))
       (refresh-file (getenv "COMPALL_REFRESH"))
       (refresh (and refresh-file
                     (or (compall-gen--name-list refresh-file)
                         (error "No names to refresh in %s" refresh-file))))
       (exclude (make-hash-table :test 'eq))
       (exclude-file (or (getenv "COMPALL_EXCLUDE") "tools/ai/compall2-exclude.txt"))
       (baked (getenv "COMPALL_BASE_ROWS"))
       ;; Checked before the harvest, so that a wrong entry costs no harvest.
       (retired (and baked (compall-gen--retired-names compall-gen-retired-rows-file)))
       (names nil) (rows nil) (skipped 0) (src (compall-gen--sources)) (bcsrc (compall-gen--sources t)) (vsrc (compall-gen--vendor-sources))
       ;; The byte-code JIT's dispatcher, which every byte-code call goes through.
       (jit (let ((tbl (make-hash-table :test 'eq)))
              (dolist (f (compall-gen--read-forms "lisp/nelisp-bytecode-jit.el"))
                (compall-gen--defuns f tbl nil))
              tbl)))
  (when (file-readable-p exclude-file)
    (with-temp-buffer
      (insert-file-contents exclude-file)
      (dolist (l (split-string (buffer-string) "\n" t))
        (let ((w (split-string l " " t)))
          (puthash (intern (car w)) (or (cadr w) "excluded") exclude)))))
  ;; These exact byte-code adoption contracts are authoritative. Derive their
  ;; names instead of discovering one rejected provider after each full build.
  (let ((contracts '(("Native variable-alias bytecode selection drift" . "required-variable-alias-bytecode")
                     ("Native buffer-local bytecode selection drift" . "required-buffer-local-bytecode")))
        (found nil) (required nil))
    (cl-labels
        ((names (node reason)
           (when (consp node)
             (if (and (eq (car node) 'quote) (consp (cadr node))
                      (cl-every #'stringp (cadr node)))
                 (dolist (name (cadr node))
                   (cl-pushnew (intern name) required)
                   (puthash (intern name) reason exclude))
               (names (car node) reason)
               (names (cdr node) reason))))
         (walk (node)
           (when (consp node)
             (when (eq (car node) 'unless)
               (dolist (body (cddr node))
                 (let ((contract (and (consp body) (eq (car body) 'error)
                                      (assoc (cadr body) contracts))))
                   (when contract
                     (cl-pushnew (car contract) found :test #'equal)
                     (names (cadr node) (cdr contract))))))
             (walk (car node))
             (walk (cdr node)))))
      (dolist (form (compall-gen--read-forms "scripts/nelisp-standalone-build.el"))
        (walk form)))
    (unless (= (length found) (length contracts))
      (error "Required bytecode provider contract discovery drift: %S" found))
    (princ (format "compall-gen: authoritative bytecode providers %d names %S\n"
                   (length required) (sort required (lambda (a b) (string< (symbol-name a) (symbol-name b)))))))
  ;; Pre-generated bytecode fsets bypass the defun keep-as-source transform.
  ;; Discover all such providers; do not silently harvest their unrelated source
  ;; definitions (which can depend on macros omitted by the block generator).
  (let* ((providers (compall-gen--embedded-bytecode-providers))
         (pin (compall-gen--name-list (or (getenv "COMPALL_PIN") "tools/ai/compall2-pin.txt"))))
    (dolist (name providers)
      (when (and (fboundp name) (byte-code-function-p (symbol-function name)))
        (when (memq name pin)
          (error "Pinned row unavailable: embedded bytecode provider %S" name))
        (puthash name "embedded-bytecode-provider-no-runtime-source" exclude)))
    (princ (format "compall-gen: embedded bytecode providers %d names %S\n"
                   (length providers) providers)))
  ;; Candidates: the pinned names, then the profile's selection in rank order.
  (let* ((pin (or refresh
                  (compall-gen--name-list
                   (or (getenv "COMPALL_PIN") "tools/ai/compall2-pin.txt"))))
         (stale (and baked (not refresh) (compall-gen--stale-base-names baked)))
        (sel (unless refresh
               (compall-gen--name-list
                (or (getenv "COMPALL_SELECT") "tools/ai/compall2-select.txt"))))
        (seen (make-hash-table :test 'eq)))
    (when stale
      (princ (format "compall-gen: stale base rows %d %S\n" (length stale) stale)))
    (setq compall-gen--stale stale)
    (dolist (n (append pin stale sel))
      (unless (gethash n seen)
        (puthash n t seen)
        (if (memq n compall-gen--boot-names) (push n names)
          (setq skipped (1+ skipped))
          (princ (format "GEN %s skip not-a-boot-function\n" n)))))
    (setq names (nreverse names))
    (setq compall-gen--pinned pin))
  (dolist (name names)
    (let* ((bc (byte-code-function-p (symbol-function name)))
           (local-sources (gethash name (if bc bcsrc src)))
           (gnu-sources (gethash name vsrc))
           (gnu-forms (and baked bc (compall-gen--provider-forms name gnu-sources t)))
           (vendor (or (memq name compall-gen--vendor-source-probes) gnu-forms))
           (forms (if local-sources (mapcar #'cdr local-sources)
                    (and vendor (or gnu-forms (mapcar #'cdr gnu-sources)))))
           ;; Check reader source candidates only when the image holds
           ;; their provider. GNU-only rows use their existing harvest path.
           (sources (when local-sources
                      (let ((entries (append local-sources gnu-sources)))
                        (if baked
                            (compall-gen--provider-forms name entries)
                          (mapcar #'cdr entries)))))
           ;; A byte-code function (adopted by the build's byte-code pass) is compiled
           ;; from its one source definition: with a row the pass keeps it as source.
           ;; Selected GNU rows also use that source when the seed image holds
           ;; macro-expanded bodies or FX records with prepared lambdas.
           (probe (and (or bc vendor) compall-gen--bytecode
                       (= (length forms) 1) (make-symbol "compall-gen-probe")))
           ;; Lisp-backed primitives report as subrs to function-info. Use
           ;; their canonical backing closure, including its live fx key.
           (fn (cond (probe (compall-gen--closure-of
                                   (car forms) probe nil
                                   (and bc (listp (aref (symbol-function name) 0)))))
                     (bc nil)
                     (t (compall-gen--fn (symbol-function name)))))
           (rec (and fn (compall-gen--fx-record (or probe name) fn)))
           (c (and (vectorp rec) (not (memq (aref rec 1) '(-1 -2)))
                   (ignore-errors (nelisp-fxir-recompile fn))))
           (refreshed (and baked
                           (compall-gen--refresh-compiler-macro-record name fn rec c)))
           (rec (or refreshed rec))
           ;; A pinned name without a base row can have a stale record too.
           (rec (if (and baked c (memq name compall-gen--pinned)
                         (not (nelisp-nc--code-same-p (car c) (aref rec 0))))
                    (compall-gen--rerecord name fn)
                  rec))
           (irlen (and c (nth 2 c) (length (prin1-to-string (nth 2 c)))))
           (reason
            (cond ((gethash name exclude) (gethash name exclude))
                  ((and bc (not compall-gen--bytecode)) "bytecode-adopted")
                  ((and bc (null forms)) "bytecode-no-source")
                  ((and bc (null probe)) "bytecode-several-sources")
                  ((and bc (null fn)) "bytecode-source-not-closure")
                  ((not (vectorp rec)) (if bc "bytecode-fx-declined" "no-fx-record"))
                  ((memq (aref rec 1) '(-1 -2)) "intrinsic-record")
                  ((or (null c) (null (nth 2 c)) (not (nelisp-nc--code-same-p (car c) (aref rec 0))))
                   "recompile-differs")
                  ((and (> irlen max-ir)
                        (not (and (or (memq name compall-gen--pinned)
                                      (memq name compall-gen--stale))
                                  (boundp 'nelisp-nc--table)
                                  (assq name nelisp-nc--table))))
                   (format "ir-size %d" irlen))
                  ;; The fx compiler and its registration: the install pass and
                  ;; the census run them while converting or checking rows.
                  ((string-prefix-p "nelisp--fx-" (symbol-name name)) "fx-compiler")
                  ((gethash name jit) "bytecode-jit")
                  ((and sources (not bc)
                        (let ((args (compall-gen--fn-part fn :arglist)))
                          (not (or (compall-gen--source-same-p sources (nth 2 c) (car c)
                                                               args nil (and baked fn))
                                   (and (or baked (memq name compall-gen--expanded-source-owners))
                                        (compall-gen--source-same-p sources (nth 2 c) (car c)
                                                                    args t (and baked fn)))))))
                   "source-differs"))))
      (if reason
          (progn (setq skipped (1+ skipped)) (princ (format "GEN %s skip %s\n" name reason)))
        (push (list name nil (max 0 (nth 1 c)) (nelisp-fxir-callees (nth 2 c) (car c)) (nth 2 c)
                    (list (aref rec 2) (aref rec 5) (aref rec 6)))
              rows))))
  (setq rows (nreverse rows))
  ;; Budget: the first COMPALL_MAX_ROWS eligible candidates, pinned ones first.
  (let ((max-rows (if (getenv "COMPALL_MAX_ROWS") (string-to-number (getenv "COMPALL_MAX_ROWS"))
                    compall-gen-max-rows))
        (meta (if (getenv "COMPALL_META_BUDGET") (string-to-number (getenv "COMPALL_META_BUDGET"))
                compall-gen-meta-budget))
        (kept nil) (n 0) (used 0))
    (dolist (r rows)
      (let ((cost (compall-gen--meta-cost r)))
        (if (or (memq (car r) compall-gen--pinned)
                (and (< n max-rows) (<= (+ used cost) meta)))
            (progn (setq n (1+ n)) (push r kept)
                   (unless (memq (car r) compall-gen--pinned) (setq used (+ used cost))))
          (setq skipped (1+ skipped))
          (princ (format "GEN %s skip budget\n" (car r))))))
    (princ (format "compall-gen: metadata estimate of the selected rows %d of %d\n" used meta))
    (when refresh
      (dolist (name refresh)
        (unless (assq name kept)
          (error "Requested row was not generated: %s" name)))
      (let* ((declaration
              (assq 'defconst (compall-gen--read-forms out)))
             (old-rows (cadr (nth 2 declaration))))
        (unless (and (eq (nth 1 declaration) 'nelisp-fxir-native-data)
                     (consp old-rows))
          (error "No previous FXIR rows in %s" out))
        (dolist (row old-rows)
          (unless (memq (car row) refresh)
            (push row kept)))))
    (setq rows (sort kept (lambda (a b) (string< (symbol-name (car a)) (symbol-name (car b))))))
    (princ (format "compall-gen: max-rows %d\n" max-rows)))
  (when baked
    ;; Require every requested baked provider before publishing any output.
    ;; Prefer a freshly harvested baked body over a boot definition.
    (let ((missing (delq nil (mapcar (lambda (name)
                                      (unless (assq name rows) name))
                                    compall-gen--pinned))))
      (when missing
        (princ (format "compall-gen: missing baked providers %S\n" missing))
        (kill-emacs 1)))
    (load (expand-file-name baked) nil t t)
    (dolist (row nelisp-fxir-native-data)
      (unless (assq (car row) rows)
        (push (copy-sequence row) rows)))
    (setq rows (sort rows (lambda (a b)
                            (string< (symbol-name (car a))
                                     (symbol-name (car b)))))))
  (when (and (equal (expand-file-name out)
                    (expand-file-name "lisp/nelisp-fxir-native-data.el"))
             (not (getenv "COMPALL_BASE_ROWS"))
             (not (getenv "COMPALL_PIN")))
    (let ((missing (delq nil (mapcar (lambda (name)
                                       (unless (assq name rows) name))
                                     (compall-gen--name-list
                                      "tools/ai/compall-baked-pin.txt")))))
      (when missing
        (princ (format "compall-gen: missing baked providers %S\n" missing))
        (princ "See the two-pass formal build in tools/ai/compall-gen.el.\n")
        (kill-emacs 1))))
  ;; Candidate pins include non-row providers. Protect the actual previous
  ;; cohort at final publication, before overwriting its evidence.
  (when (and baked (file-readable-p out))
    (compall-gen--require-previous-rows out rows retired))
  (let ((id compall-gen-id-base))
    (dolist (r rows)
      (setcar (cdr r) id)
      (princ (format "GEN %s ok %d\n" (car r) id))
      (setq id (1+ id))))
  (with-temp-file out
    (insert ";;; nelisp-fxir-native-data.el --- generated fxir rows (nativecomp)  -*- lexical-binding: t -*-\n\n"
            ";; GENERATED by tools/ai/compall-gen.el -- do not edit rows by hand.\n"
            ";; Rows (NAME ID NLOCALS CALLEES IR (MIN MAX REST)): the functions of a NeLisp\n"
            ";; image built from these sources named in tools/ai/compall2-pin.txt (rows earlier\n"
            ";; lanes harvested) and tools/ai/compall2-select.txt (ranked by a dynamic profile of\n"
            ";; the survey rows, tools/ai/compall2-rank.py) whose definition is a closure with an\n"
            ";; ordinary fx record, or byte code with one source definition, compiled as the\n"
            ";; install pass does, in rank order within the metadata budget.\n"
            (format ";; Ids are %d plus the rank of the name\n" compall-gen-id-base)
            ";; in `string<' order.  A stale row is harmless: the install pass compares fxir\n"
            ";; and callees and leaves a changed function on the word VM;\n"
            ";; tools/ai/native-row-census.sh finds stale rows.  Regenerate with the\n"
            ";; two-pass build in tools/ai/compall-gen.el.\n\n"
            "(defconst nelisp-fxir-native-data\n  '(")
    (let ((print-length nil) (print-level nil))
      (dolist (r rows) (insert (prin1-to-string r) "\n    ")))
    (insert "))\n\n(provide 'nelisp-fxir-native-data)\n;;; nelisp-fxir-native-data.el ends here\n"))
  (princ (format "compall-gen: rows=%d skipped=%d\n" (length rows) skipped)))
(kill-emacs 0)
