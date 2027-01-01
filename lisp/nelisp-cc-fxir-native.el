;;; nelisp-cc-fxir-native.el --- fxir -> native code for prelude closures (nativecomp N1) -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Stage N1 of target/nativecomp/DESIGN.md (worktree resume-4943-20261024):
;; lowering of the fx compiler's fxir (`nelisp--fx-want-ir' in
;; scripts/nelisp-stdlib-prelude.el) to the AOT dialect on runtime WORDs.
;;
;; Input: rows harvested from a running image into
;; lisp/nelisp-fxir-native-data.el (tools/ai/nc1-harvest.el):
;;   (NAME ID NLOCALS CALLEES IR)
;; CALLEES are the names the IR's call nodes call, in walk order: the
;; lowering inlines GNU's byte-opcode primitives (car, cdr, eq, aref, ...)
;; by name, so the install pass converts a record only when its fxir and its
;; callees are both the harvested ones (scripts/nelisp-fxir-native-install.el).
;;
;; Output: one dialect defun nc_ID (code env out args nparams argw wout) per
;; row -- `m5_fx_run_body''s signature minus NLOCALS; the VM runs it for a
;; record whose NLOCALS is -(16+ID) -- plus the dispatcher nc_run and a few
;; shared out-of-line slow paths.  The code shape follows DESIGN 4.4:
;;  - a tree walk over the structured fxir: real branches and loops, no pc
;;    dispatcher, no operand stack;
;;  - locals and temporaries are `let*' variables, i.e. frame slots under the
;;    compiler's stack maps; nothing tagged stays in a register across a call;
;;  - a call stages its arguments in a small rooted window (one
;;    `nl_root_frame' per activation: arguments, result word, the two words
;;    `m5_fx_callout' keeps the callee's definition in), as the VM's operand
;;    stack does;
;;  - inline fast paths with a type test for the VM's fixnum ops and GNU's
;;    opcode primitives; every other case is the generic call (the same
;;    helpers the VM uses), so results are the VM's by construction;
;;  - non-local exits are the fx status protocol: a failing helper's rc is
;;    kept in ST, the rest of the body is skipped by `(if (= st 0) ...)'
;;    guards, and the single exit unbinds the activation's dynamic bindings.
;;
;; compall2: loads from a raw address -- the activation's window MEM, a cons
;; or vector address (WORD minus its tag), a catch node, the staged words --
;; are `ptr-read-u64'.  The heap-accessor lowering turns `heap-read-u64' at
;; offsets 0-24 of a base it cannot classify into an out-of-line
;; `nl_string_read64' call (lisp/nelisp-heap-accessors.el), whose String test
;; can never hold for an 8-aligned address: it cost a call on every inlined
;; car/cdr and after every call-out, and one relocation each in the unit's
;; metadata (3,629 of the 9,450 relocations of fxir-native.o on v35).
;;
;; The opcode primitives are inlined without a function-cell guard, as GNU's
;; byte compiler compiles `car' to Bcar: a later (fset 'car ...) is not seen
;; by compiled code (GNU-faithful; the VM honoured it).  Every other call goes
;; through the live function cell.
;;
;; Compiler lowering only: no reader builtin, no :lit arm, no data blob.

;;; Code:

(require 'cl-lib)
(require 'nelisp-value-layout)
(require 'nelisp-cc-fxir-rows)
(require 'nelisp-cc-fxir-effects)
(eval-when-compile (require 'nelisp-value-width))

(declare-function nelisp-cc-fxir-facts-analyze "nelisp-cc-fxir-facts" (row &optional code))
(declare-function nelisp-cc-fxir-facts-verify "nelisp-cc-fxir-facts" (row code candidate))
(eval-when-compile (defvar nelisp-cc-fxir-facts--origin-schema))

(declare-function nelisp-cc-fxir-analysis-row "nelisp-cc-fxir-analysis" (row &optional code))
(declare-function nelisp-cc-fxir-admission-rows "nelisp-cc-fxir-admission" (snapshot))

(defvar nelisp-cc-fxir-native-condition-facts nil
  "Consume recomputed row-local Boolean condition facts; default nil.")

(defvar nelisp-cc-fxir-native-diagnostics nil
  "Non-nil enables compiler-only M0 row analysis; default emits identical DSL.")

(defvar nelisp-cc-fxir-native-diagnostic-function #'ignore
  "Function receiving one structured M0 row report when diagnostics is enabled.")

;; ---- per-function generator state ----
(defvar nelisp-cc-fxir-native--live-calls nil
  "Do not lower generic FX calls to fixed GNU byte opcodes.
Source loader rows must retain the live dispatch of the source FX VM.")

(defvar nelisp-cc-fxir-native--temps nil "Temporaries of the function being generated.")
(defvar nelisp-cc-fxir-native--callees nil "Remaining callee names, in walk order.")
(defvar nelisp-cc-fxir-native--maxargc 0 "Largest staged argument count.")
(defvar nelisp-cc-fxir-native--ncatch 0
  "Catch nodes of the function being generated (three window words each).")
(defvar nelisp-cc-fxir-native--mutant nil
  "Non-nil generates a deliberately wrong `<' (as `>'): the negative control.")

(defun nelisp-cc-fxir-native--temp ()
  "A fresh temporary variable (a stack-mapped frame slot, nil at entry)."
  (let ((v (intern (format "t%d" (length nelisp-cc-fxir-native--temps)))))
    (push v nelisp-cc-fxir-native--temps)
    v))

(defun nelisp-cc-fxir-native--local (n) (intern (format "l%d" n)))

(defun nelisp-cc-fxir-native--cv (k)
  "The code-vector word K, read where the VM reads it."
  ;; (* K 8) stays a form: a computed address keeps a physical load, as in
  ;; `m5_fx_run_body'.
  `(heap-read-u64 (+ base (* ,k 8)) 0))

;; A lowered node is (STMTS . VALUE): STMTS a list of (FALLIBLE . FORM) run
;; in order, VALUE a pure expression (a variable, an immediate or a
;; code-vector read) valid right after STMTS.  FALLIBLE forms may leave a
;; non-zero ST; everything after them runs under `(if (= st 0) ...)'.

(defun nelisp-cc-fxir-native--pure-p (v)
  "Non-nil when V needs no copy: an immediate or a code-vector read."
  (or (integerp v) (eq (car-safe v) 'heap-read-u64)))

(defun nelisp-cc-fxir-native--hold (low)
  "LOW with its value copied to a fresh temporary unless pure."
  (if (nelisp-cc-fxir-native--pure-p (cdr low)) low
    (let ((v (nelisp-cc-fxir-native--temp)))
      (cons (append (car low) (list (cons nil `(setq ,v ,(cdr low))))) v))))

(defun nelisp-cc-fxir-native--block (stmts)
  "One dialect form running STMTS, each group after a fallible form guarded."
  (let ((groups nil) (cur nil))
    ;; Split after every fallible statement.
    (dolist (s stmts)
      (push (cdr s) cur)
      (when (car s) (push (nreverse cur) groups) (setq cur nil)))
    (when cur (push (nreverse cur) groups))
    (setq groups (nreverse groups))
    (let ((out nil) (first t))
      (dolist (g groups)
        (let ((form (if (cdr g) (cons 'seq g) (car g))))
          (push (if first form `(if (= st 0) ,form 0)) out))
        (setq first nil))
      (cond ((null out) 0)
            ((null (cdr out)) (car out))
            (t (cons 'seq (nreverse out)))))))

(defun nelisp-cc-fxir-native--fallible-p (stmts)
  (cl-some #'car stmts))

(defun nelisp-cc-fxir-native--op-fallible-p (op)
  "Non-nil when the effect table says op keyword OP itself may leave ST non-zero.
That is: it may signal, call Lisp or exit nonlocally.  An unknown OP is
fallible (the table's conservative class)."
  (let ((e (nelisp-cc-fxir-effects-of op)))
    (and (or (plist-get e :may-signal) (plist-get e :may-call-lisp)
             (plist-get e :nonlocal-exit))
         t)))

(defun nelisp-cc-fxir-native--call-fallible-p (callee)
  "Non-nil when a :call to CALLEE may leave ST non-zero (callee-refined class)."
  (let ((e (nelisp-cc-fxir-effects-call-of callee)))
    (and (or (plist-get e :may-signal) (plist-get e :may-call-lisp)
             (plist-get e :nonlocal-exit))
         t)))

(defun nelisp-cc-fxir-native--effects-consistent-p (node lowered &optional callee)
  "Test-time check that LOWERED (from NODE) agrees with the effect table.
For a :call NODE the optional CALLEE selects the callee-refined class.
Return nil when NODE's op is unknown, or is classified non-fallible yet
LOWERED carries a fallible statement that no descendant of NODE justifies
\(a descendant op, or a `:varbind' let item, that the table calls fallible).
Not used on the lowering path."
  (let ((op (car-safe node)))
    (and (assq op nelisp-cc-fxir-effects-table)
         (or (if (and (eq op :call) callee)
                 (nelisp-cc-fxir-native--call-fallible-p callee)
               (nelisp-cc-fxir-native--op-fallible-p op))
             (not (nelisp-cc-fxir-native--fallible-p (car lowered)))
             (nelisp-cc-fxir-native--descendant-fallible-p node)))))

(defun nelisp-cc-fxir-native--descendant-fallible-p (node)
  "Non-nil when some strict descendant keyword form of NODE is fallible."
  (let ((found nil))
    (cl-labels ((walk (x)
                  (when (consp x)
                    (when (and (keywordp (car x))
                               (nelisp-cc-fxir-native--op-fallible-p (car x)))
                      (setq found t))
                    (dolist (y (if (proper-list-p x) x (list (car x) (cdr x))))
                      (walk y)))))
      (dolist (y (cdr-safe node)) (walk y)))
    found))

(defvar nelisp-cc-fxir-native--condition-sites nil)
(defvar nelisp-cc-fxir-native--condition-row nil)
(defvar nelisp-cc-fxir-native--condition-syntax nil)
(defvar nelisp-cc-fxir-native--condition-hash nil)

(defun nelisp-cc-fxir-native--condition-map (body proofs syntax-hash)
  "Return unique original condition nodes authenticated by PROOFS."
  (let ((counts (make-hash-table :test 'eq))
        (conditions (make-hash-table :test 'equal))
        (active (make-hash-table :test 'eq)) (steps 0) (ok t))
    (cl-labels
        ((walk (node path depth)
           (setq steps (1+ steps))
           (when (or (> steps 10000) (> depth 48) (not (proper-list-p node))
                     (gethash node active))
             (setq ok nil))
           (when ok
             (puthash node (1+ (gethash node counts 0)) counts)
             (puthash node t active)
             (pcase (car node)
               ((or :const :nil :slot :varref :alias :late-ref :late-special-p) nil)
               ((or :setslot :late-set) (walk (nth 2 node) (append path '(2)) (1+ depth)))
               ((or :seq :prog1)
                (let ((i 1))
                  (dolist (child (nthcdr 1 node))
                    (walk child (append path (list i)) (1+ depth))
                    (setq i (1+ i)))))
               (:if
                (puthash (append path '(1)) (nth 1 node) conditions)
                (walk (nth 1 node) (append path '(1)) (1+ depth))
                (walk (nth 2 node) (append path '(2)) (1+ depth))
                (walk (nth 3 node) (append path '(3)) (1+ depth)))
               (:while
                (puthash (append path '(1)) (nth 1 node) conditions)
                (walk (nth 1 node) (append path '(1)) (1+ depth))
                (walk (nth 2 node) (append path '(2)) (1+ depth)))
               (:let
                (let ((i 0))
                  (dolist (binding (nth 1 node))
                    (walk (nth 2 binding) (append path (list 1 i 2)) (1+ depth))
                    (setq i (1+ i))))
                (walk (nth 2 node) (append path '(2)) (1+ depth)))
               ((or :call :inline)
                (let ((i 3))
                  (dolist (child (nthcdr 3 node))
                    (walk child (append path (list i)) (1+ depth))
                    (setq i (1+ i)))))
               (_ (setq ok nil)))
             (remhash node active))))
      (walk body '(1) 0)
      (when ok
        (let (sites)
          (dolist (entry proofs)
            (let* ((path (car entry)) (proof (cadr entry))
                   (node (gethash path conditions)))
              (when (and node (= (gethash node counts 0) 1)
                         (equal path (plist-get proof :path))
                         (equal syntax-hash (plist-get proof :syntax-sha256)))
                (push node sites))))
          (nreverse sites))))))

(defun nelisp-cc-fxir-native--facts-candidate-bounded-p (candidate)
  "Return non-nil only for a bounded acyclic plist-shaped CANDIDATE graph.
Inspect conses iteratively so malformed analyzer output cannot recurse or
loop before the producer verifier sees its private copy."
  (let ((stack (list (vector candidate 0 nil)))
        (active (make-hash-table :test 'eq))
        (nodes 0) (string-bytes 0) (ok (consp candidate)))
    (while (and stack ok)
      (let* ((frame (pop stack))
             (node (aref frame 0))
             (depth (aref frame 1))
             (exit (aref frame 2)))
        (cond
         (exit (remhash node active))
         ((consp node)
          (setq nodes (1+ nodes))
          (if (or (> nodes 100000) (> depth 512) (gethash node active))
              (setq ok nil)
            (puthash node t active)
            (push (vector node depth t) stack)
            (push (vector (cdr node) (1+ depth) nil) stack)
            (push (vector (car node) (1+ depth) nil) stack)))
         ((stringp node)
          (setq string-bytes (+ string-bytes (string-bytes node)))
          (when (> string-bytes 1048576) (setq ok nil)))
         ((or (symbolp node) (numberp node)) nil)
         (t (setq ok nil)))))
    ok))

(defun nelisp-cc-fxir-native--facts-owned-copy (value)
  "Copy previously bounded VALUE with private cons cells and strings.
The raw metadata guard must run first. Text properties have no facts
semantics, so discard them rather than retaining property-value aliases."
  (let* ((root (list nil)) (stack (list (vector value root nil))))
    (while stack
      (let* ((frame (pop stack)) (source (aref frame 0))
             (target (aref frame 1)) (tail (aref frame 2))
             (copy (cond ((consp source) (cons nil nil))
                         ((stringp source) (substring-no-properties source))
                         (t source))))
        (if tail (setcdr target copy) (setcar target copy))
        (when (consp source)
          (push (vector (cdr source) copy t) stack)
          (push (vector (car source) copy nil) stack))))
    (car root)))

(defun nelisp-cc-fxir-native--condition-snapshot (row)
  "Recompute and verify private Boolean condition evidence for ROW."
  (condition-case nil
      (progn
        (require 'nelisp-cc-fxir-facts)
        (let ((candidate (nelisp-cc-fxir-facts-analyze row nil)))
          (when (nelisp-cc-fxir-native--facts-candidate-bounded-p candidate)
            (let* ((facts (nelisp-cc-fxir-native--facts-owned-copy candidate))
                   (analysis (nelisp-cc-fxir-analysis-row row))
                   (hash (plist-get facts :analysis-hash)))
              (when (and (plist-get facts :valid)
                         (eql (plist-get facts :schema) 2)
                         (eql (plist-get facts :origin-schema)
                              nelisp-cc-fxir-facts--origin-schema)
                         (stringp hash)
                         (equal hash (plist-get analysis :syntax-sha256))
                         (nelisp-cc-fxir-facts-verify row nil facts))
                (list :syntax (nelisp-cc-fxir-native--facts-owned-copy (nth 4 row))
                      :hash (substring-no-properties (plist-get analysis :syntax-sha256))
                      :sites (nelisp-cc-fxir-native--condition-map
                              (nth 1 (nth 4 row))
                              (plist-get facts :boolean-truth-tests) hash)))))))
    (error nil)))

(defun nelisp-cc-fxir-native--truthy (v &optional original-node)
  "Dialect test (1/0) that word V is not nil (a legacy view goes out of line)."
  (if (and original-node (memq original-node nelisp-cc-fxir-native--condition-sites)
           nelisp-cc-fxir-native--condition-row
           (equal (nth 4 nelisp-cc-fxir-native--condition-row)
                  nelisp-cc-fxir-native--condition-syntax)
           (stringp nelisp-cc-fxir-native--condition-hash))
      `(vw-isnt nil ,v)
    `(if (vw-is nil ,v) 0 (if (vw-isnt view ,v) 1 (nc_truthy_slow ,v)))))

(defun nelisp-cc-fxir-native--frame-forms (argc)
  (setq nelisp-cc-fxir-native--maxargc (max nelisp-cc-fxir-native--maxargc argc))
  nil)

;; The activation's rooted window, reserved on first use (`--ensure'):
;; mem[0] the result word, mem[1..2] the call-out's definition words,
;; mem[3..] staged arguments, then the parameter words of a list call.
(defconst nelisp-cc-fxir-native--ensure
  '(if (= mem 0) (setq mem (nl_root_frame env fsize)) 0)
  "Reserve the window; `nc_call*' answer -4 (root exhausted) while MEM is 0.")

;; nativecomp N2: a function that calls at all reserves its window and view
;; slot once at entry (`--eager') instead of testing both before every call:
;; per call site that is two branches less, and the AOT compiler's time grows
;; faster than linearly with the size of the function it compiles.
(defvar nelisp-cc-fxir-native--eager (not (getenv "NC2_LAZY"))
  "Non-nil reserves the window at entry when the function uses it.")
(defvar nelisp-cc-fxir-native--uses-window nil
  "Non-nil once the function being generated has used its window.")

(defun nelisp-cc-fxir-native--win ()
  "Statements making the window and view slot available before a call."
  (setq nelisp-cc-fxir-native--uses-window t)
  (unless nelisp-cc-fxir-native--eager
    (list (cons nil nelisp-cc-fxir-native--ensure)
          (cons nil '(if (= oslot 0) (if (= mem 0) 0 (setq oslot (nl_root_reserve env))) 0)))))

(defun nelisp-cc-fxir-native--memchk (form)
  "FORM, or -4 while no window could be reserved (lazy mode only)."
  (setq nelisp-cc-fxir-native--uses-window t)
  (if nelisp-cc-fxir-native--eager form `(if (= mem 0) -4 ,form)))

(defun nelisp-cc-fxir-native--call-stmts (site vals argc &optional entry)
  "Statements calling SITE on VALS through ENTRY or the generic CALL.
Answers (STMTS . RESULT-TEMP)."
  (nelisp-cc-fxir-native--frame-forms argc)
  (let ((r (nelisp-cc-fxir-native--temp)))
    (cons (append
           (nelisp-cc-fxir-native--win)
           (list
                (cons (nelisp-cc-fxir-native--op-fallible-p :call) (if (and (null entry) (<= argc 3))
                            `(setq st (,(intern (format "nc_call%d" argc)) env ,site mem oslot ,@vals))
                          `(seq ,@(let ((i 0) (f nil))
                                    (dolist (v vals) (push `(ptr-write-u64 (+ mem (* ,(+ 3 i) 8)) 0 ,v) f)
                                            (setq i (1+ i)))
                                    (nreverse f))
                                (setq st (,(or entry 'nc_call) env ,site (+ mem 24) ,argc mem oslot)))))
                (cons nil `(setq ,r (ptr-read-u64 mem 0)))))
          r)))

(defun nelisp-cc-fxir-native--args (nodes)
  "Lower argument NODES left to right; answers (STMTS . VALUES).
A value is copied to a temporary only when a later argument runs statements
(it may assign a slot or call)."
  (let* ((lows (mapcar #'nelisp-cc-fxir-native--lower nodes))
         (stmts nil) (vals nil) (rest lows))
    (while rest
      (let ((low (car rest)))
        (when (cl-some #'car (cdr rest))
          (setq low (nelisp-cc-fxir-native--hold low)))
        (setq stmts (append stmts (car low)))
        (push (cdr low) vals))
      (setq rest (cdr rest)))
    (cons stmts (nreverse vals))))

(defconst nelisp-cc-fxir-native--logand-subr-hdr-id 44
  "Header id byte (bits 8-15) of the immutable Subr object for `logand':
its directcall id 27 (`nelisp-standalone--directcall-specs') plus 17, the bias
`nelisp-standalone--subr-desc' stores.  Only that primitive's Subr object
carries it.  `logior' has no directcall id, hence no identity token: it is
deliberately not inlined.")

(defun nelisp-cc-fxir-native--subr-guard (site id)
  "Dialect test: the live function cell of SITE's symbol is the Subr object
whose header id byte is ID (answers non-zero), else 0.
GNU has no opcode for `logand', so an `fset' or advice of the symbol must be
honoured.  What is compared: the symbol's live function cell word (symbol
object + 18, read afresh on every execution as `nc_site_sym' / the site-rec
guard do), which must be a Subr object (header kind 20) whose header bits 8-15
equal ID.  `fset' to a closure, a symbol, another subr or an advice object
changes the cell, so the test fails and the generic call runs.  SITE is the
call cache vector (kind 8, symbol in slot 0) or the symbol itself."
  `(let* ((lgs ,site)
          (lgsym (if (vw-is vectorlike lgs)
                     (if (< lgs 4096) 0
                       (let* ((lgh (ptr-read-u64 (vw-addr vectorlike lgs) 0)))
                         (if (= (logand lgh 63) 8) (ptr-read-u64 (vw-addr vectorlike lgs) 8)
                           (if (= (logand lgh 63) 4) lgs 0))))
                   0))
          (lgsy (if (vw-is symbol lgsym)
                    (if (< lgsym 4096) 0
                      (if (= (logand (ptr-read-u64 (vw-addr symbol lgsym) 0) 63) 4) lgsym 0))
                  0))
          (lgfn (if (= lgsy 0) 0 (ptr-read-u64 (+ lgsy (vw-off symbol 24)) 0))))
     (if (vw-is vectorlike lgfn)
         (if (< lgfn 4096) 0
           (if (= (logand (ptr-read-u64 (vw-addr vectorlike lgfn) 0) 63) 20)
               (= (logand (shr (ptr-read-u64 (vw-addr vectorlike lgfn) 0) 8) 255) ,id)
             0))
       0)))

(defun nelisp-cc-fxir-native--nary-fast (op r vals)
  "Dialect statement setting R to the tagged fixnum chain OP over VALS
\(OP is `+' or `-', at least three VALS), or to -1 for the generic call.
Same checks as the binary `:inline' arm: every word a fixnum (tag 01) and no
partial result leaving the 62-bit range.  -1 never is a fixnum word."
  (let* ((fix (let ((e `(vw-is fixnum ,(car (last vals)))))
                (dolist (v (cdr (reverse vals)))
                  (setq e `(if (vw-is fixnum ,v) ,e 0)))
                e))
         (ok `(= (vw-fixnum-sar (vw-fixnum-scale-shl ,r)) ,r))
         ;; Innermost: tag the final result.
         (acc `(setq ,r (vw-fixnum-shl ,r))))
    (dolist (v (reverse (nthcdr 2 vals)))
      (setq acc `(seq (setq ,r (,op ,r (vw-fixnum-sar ,v)))
                      (if ,ok ,acc (setq ,r -1)))))
    ;; ACC now applies the third..last steps; each step checks its result.
    ;; The final tagging is wrapped by the last check; the first step follows.
    `(if ,fix
         (seq (setq ,r (,op (vw-fixnum-sar ,(nth 0 vals)) (vw-fixnum-sar ,(nth 1 vals))))
              (if ,ok ,acc (setq ,r -1)))
       (setq ,r -1))))

(defun nelisp-cc-fxir-native--array-fast (name a b c site)
  "Lower checked vector and record accesses for NAME."
  (let* ((raw (memq name '(nelisp--raw-aref nelisp--raw-aset)))
         (write (memq name '(aset nelisp--raw-aset)))
         (access
          (if write
              `(if ,(if raw `(vw-isnt view ,c) 1)
                   (seq
                    (if (and (= array-kind 8) (= (logand array-header 192) 192))
                        (wf_dirty)
                      (atomic-fetch-add 268435544 1))
                    (ptr-write-u64 array-data array-offset
                                   ,(if raw c
                                      `(if (and (= array-kind 12) (vw-isnt fixnum ,c))
                                           (nl_word_canon ,c) ,c)))
                    ,c)
                 0)
            '(ptr-read-u64 array-data array-offset))))
    `(let* ((array-word ,a)
            (index-word ,b)
            (result
             (if (and (vw-is vectorlike-only array-word) (>= array-word 4096)
                      (vw-is fixnum index-word)
                      ,(if raw `(nc_raw_subr_p ,(or site 'site)) 1))
                 (let* ((array-data (vw-addr vectorlike-only array-word))
                        (array-header (ptr-read-u64 array-data 0))
                        (array-kind (logand array-header 63))
                        (array-length (sar array-header 8))
                        (index (vw-fixnum-sar index-word)))
                   (if (if (= array-kind 12)
                           (and (>= index ,(if write 1 0)) (<= index array-length))
                         (if (= array-kind 8)
                             (and (>= index 0) (< index array-length)
                                  ,(if raw 1
                                     '(and (/= array-length 7) (/= array-length 8))))
                           0))
                       (let* ((array-offset (+ 8 (* index 8))))
                         ,access)
                     0))
               0)))
       ,(cond
         (raw 'result)
         ;; The seven- and eight-slot vector shapes can be char tables.
         ;; Keep that marker check and other unusual arrays out of line.
         (write `(if (= result 0) (nc_aset_fast array-word index-word ,c) result))
         (t '(if (= result 0) (nc_aref_fast array-word index-word) result))))))

(defvar nelisp-cc-fxir-native--shared-source)

(defun nelisp-cc-fxir-native--readonly-leaf-guard ()
  "Inline the shared read-only policy before omitting a call frame.
The FXIR unit is partitioned at its existing direct-entry boundary, so
these small checks need not pay another native call at every lookup."
  (copy-tree
   (nth 3 (cl-find 'nc_readonly_leaf_ok
                   nelisp-cc-fxir-native--shared-source :key #'cadr))))

(defun nelisp-cc-fxir-native--inline-fast (name vals &optional site)
  "Dialect expression for the fast path of primitive NAME on VALS, answering
the result word, or 0 to take the generic call; nil when NAME is not inlined.
Every fast path is the one the runtime's own word helpers take for the
direct classes (cons 010, object 110, immediates).  SITE is the call-site word
form, needed by the guarded (redefinable) primitives."
  (let ((a (nth 0 vals)) (b (nth 1 vals)) (c (nth 2 vals)) (n (length vals)))
    (pcase (cons name n)
      ;; `logand' has no GNU opcode: a function-cell guard, then the tagged
      ;; words' logand (tags 01 & 01 = 01 stays a fixnum word).
      (`(logand . 2) `(if (if (vw-is fixnum ,a) (vw-is fixnum ,b) 0)
                          (if ,(nelisp-cc-fxir-native--subr-guard
                                (or site 'site) nelisp-cc-fxir-native--logand-subr-hdr-id)
                              (logand ,a ,b) 0)
                        0))
      ;; Read-only property/table lookups use the VM's effect-free word
      ;; helpers. A stale/custom hash test or an unusual value returns zero
      ;; before any callback; the normal call owns errors and Lisp re-entry.
      ;; Keep live function-cell guards, including advice and aliases.
      (`(get . 2)
       `(if (and ,(nelisp-cc-fxir-native--subr-guard (or site 'site) 116)
                 ,(nelisp-cc-fxir-native--readonly-leaf-guard))
            (wf_bytecode_w_get_fast ,a ,b) 0))
      ((or `(gethash . 2) `(gethash . 3))
       `(if (and ,(nelisp-cc-fxir-native--subr-guard (or site 'site) 118)
                 ,(nelisp-cc-fxir-native--readonly-leaf-guard))
            (nl_directcall_hash_get_leaf_w ,a ,b ,(or c '(vw-nil))) 0))
      ;; `fboundp' / `boundp' of a direct symbol object, behind the live
      ;; function-cell guard; a declined case (0) takes the generic call, which
      ;; also owns the errors.
      ((or `(fboundp . 1) `(boundp . 1))
       `(if (and ,(nelisp-cc-fxir-native--subr-guard
                   (or site 'site)
                   (+ 17 (plist-get (cdr (assq name nelisp-cc-fxir-effects-direct-subr-table))
                                    :id)))
                 ,(nelisp-cc-fxir-native--readonly-leaf-guard))
            (,(if (eq name 'fboundp) 'nc_fboundp_fast 'nc_boundp_fast) env ,a)
          0))
      ;; Bcar / Bcdr on a direct cons; nil gives nil.
      (`(car . 1) `(if (vw-is cons ,a) (ptr-read-u64 (vw-addr cons ,a) 0) (if (vw-is nil ,a) (vw-nil) 0)))
      (`(cdr . 1) `(if (vw-is cons ,a) (ptr-read-u64 (vw-addr cons ,a) 8) (if (vw-is nil ,a) (vw-nil) 0)))
      ((or `(car-safe . 1) `(cdr-safe . 1))
       `(if (vw-is cons ,a)
            (ptr-read-u64 (vw-addr cons ,a) ,(if (eq name 'car-safe) 0 8))
          (if (if (vw-is immediate ,a) 1 (vw-is string ,a)) (vw-nil) 0)))
      ;; Match the bytecode cons write, including its escape/dependency barrier.
      ((or `(setcar . 2) `(setcdr . 2))
       (let ((carp (eq name 'setcar)))
         `(if (and (vw-is cons ,a) (vw-isnt view ,b)
                   ,(nelisp-cc-fxir-native--subr-guard (or site 'site) (if carp 23 22)))
              (seq (,(if carp 'wf_dirty_fx_object 'wf_dirty_fx_cdr) ,a)
                   (ptr-write-u64 (vw-addr cons ,a) ,(if carp 0 8) ,b)
                   ,b)
            0)))
      ;; Bconsp ... Bintegerp (`wf_bytecode_predicate'): an immediate, a direct
      ;; cons (010) and a string (100) are decided by their class; an object
      ;; (110) by its header kind out of line (`nc_pred6'); a legacy view goes
      ;; out.  nc3: the string and object classes are decided here too.
      (`(consp . 1) `(if (vw-is cons ,a) (vw-t) (if (vw-is immediate ,a) (vw-nil)
                                                  (if (vw-is string ,a) (vw-nil)
                                                    (if (vw-is vectorlike ,a) (nc_pred6 58 ,a) 0)))))
      ;; Bnot: nil is the word 3 (or a legacy view); every other direct word is not nil.
      ((or `(null . 1) `(not . 1)) `(if (vw-is nil ,a) (vw-t) (if (vw-isnt view ,a) (vw-nil) 0)))
      ;; Beq: identical words, different immediates and different direct
      ;; conses are decided by identity. An immediate cannot be one of the
      ;; ordinary symbol objects (kinds 4 and 16). Keep positioned symbols
      ;; and legacy views in the word helper so their identity is preserved.
      (`(eq . 2)
       `(if (= ,a ,b) (vw-t)
          (if (if (vw-is immediate ,a)
                  (if (vw-is immediate ,b) 1
                    (if (and (vw-is vectorlike ,b) (>= ,b 4096))
                        (let* ((kind (logand (ptr-read-u8 (vw-addr vectorlike ,b) 0) 63)))
                          (or (= kind 4) (= kind 16)))
                      0))
                (if (vw-is cons ,a) (vw-is cons ,b) 0))
              (vw-nil) (if (= (wf_bytecode_w_eqw ,a ,b) 1) (vw-t) (vw-nil)))))
      (`(integerp . 1) `(if (vw-is fixnum ,a) (vw-t) (if (vw-is immediate ,a) (vw-nil)
                                                       (if (vw-is vectorlike ,a) (nc_pred6 168 ,a)
                                                         (if (vw-is view ,a) 0 (vw-nil))))))
      (`(numberp . 1) `(if (vw-is fixnum ,a) (vw-t) (if (vw-is immediate ,a) (vw-nil)
                                                      (if (vw-is vectorlike ,a) (nc_pred6 167 ,a)
                                                        (if (vw-is view ,a) 0 (vw-nil))))))
      (`(symbolp . 1) `(if (vw-is immediate ,a) (if (vw-is fixnum ,a) (vw-nil) (vw-t))
                         (if (vw-is vectorlike ,a) (nc_pred6 57 ,a)
                           (if (vw-is view ,a) 0 (vw-nil)))))
      ((or `(recordp . 1) `(vectorp . 1))
       `(if ,(nelisp-cc-fxir-native--subr-guard
              (or site 'site) (+ 17 (if (eq name 'recordp) 126 92)))
            (let* ((tag (logand ,a 7)))
              (if (= tag (vw-tag vectorlike))
                  (if (< ,a 4096) 0
                    (if (= (logand (ptr-read-u8 (vw-addr vectorlike ,a) 0) 63)
                           ,(if (eq name 'recordp) 12 8))
                        (vw-t) (vw-nil)))
                (if (= tag 0) 0 (vw-nil))))
          0))
      (`(stringp . 1) `(if (vw-is string ,a) (vw-t)
                         (if (vw-is vectorlike ,a) (nc_pred6 59 ,a)
                           (if (vw-is view ,a) 0 (vw-nil)))))
      ;; type-of predicates: header-kind tests of an object word (class 110),
      ;; guarded by the live function cell (directcall id + 17 as `recordp').
      ((or `(hash-table-p . 1) `(nelisp--native-hash-table-p . 1)
           `(byte-code-function-p . 1) `(nelisp--native-sub-char-table-p . 1)
           `(nelisp--closure-p . 1))
       (let ((spec (pcase name
                     ((or 'hash-table-p 'nelisp--native-hash-table-p) '(127 . 22))
                     ('byte-code-function-p '(138 . 17))
                     ('nelisp--native-sub-char-table-p '(137 . 24))
                     (_ '(140 . 23)))))
         `(if ,(nelisp-cc-fxir-native--subr-guard (or site 'site) (+ 17 (car spec)))
              (let* ((tag (logand ,a 7)))
                (if (= tag (vw-tag vectorlike))
                    (if (< ,a 4096) 0
                      (if (= (logand (ptr-read-u8 (vw-addr vectorlike ,a) 0) 63) ,(cdr spec)) (vw-t) (vw-nil)))
                  (if (= tag 0) 0 (vw-nil))))
            0)))
      ;; type-of: the native kernel, guarded by the live function cell (id 141);
      ;; a decline (0) takes the generic call.
      (`(type-of . 1)
       `(if ,(nelisp-cc-fxir-native--subr-guard (or site 'site) (+ 17 141))
            (bf_type_of_kernel_w ,a env)
          0))
      ;; char-table-p: kind 9 is one; vectors (8) and records (12) may be
      ;; char-tables by their contents and take the generic call.
      (`(char-table-p . 1)
       `(if ,(nelisp-cc-fxir-native--subr-guard (or site 'site) (+ 17 136))
            (let* ((tag (logand ,a 7)))
              (if (= tag (vw-tag vectorlike))
                  (if (< ,a 4096) 0
                    (let* ((k (logand (ptr-read-u8 (vw-addr vectorlike ,a) 0) 63)))
                      (if (= k 9) (vw-t) (if (= k 8) 0 (if (= k 12) 0 (vw-nil))))))
                (if (= tag 0) 0 (vw-nil))))
          0))
      ;; A Lisp primitive: kind 23 with a name in the last slot (size 2 or 5).
      (`(nelisp--lisp-primitive-p . 1)
       `(if ,(nelisp-cc-fxir-native--subr-guard (or site 'site) (+ 17 139))
            (let* ((tag (logand ,a 7)))
              (if (= tag (vw-tag vectorlike))
                  (if (< ,a 4096) 0
                    (let* ((h (ptr-read-u64 (vw-addr vectorlike ,a) 0)))
                      (if (= (logand h 63) 23)
                          (let* ((size (sar h 8)))
                            (if (if (= size 2) 1 (= size 5))
                                (if (= (ptr-read-u64 (vw-addr vectorlike ,a) (* size 8)) 0) (vw-nil) (vw-t))
                              (vw-nil)))
                        (vw-nil))))
                (if (= tag 0) 0 (vw-nil))))
          0))
      (`(listp . 1) `(if (vw-is nil ,a) (vw-t) (if (vw-is cons ,a) (vw-t)
                                                 (if (vw-is vectorlike ,a) (nc_pred6 60 ,a)
                                                   (if (vw-is view ,a) 0 (vw-nil))))))
      ;; Bleq / Bgeq on two fixnums (GNU arithcompare's fixnum case).
      (`(<= . 2) `(if (if (vw-is fixnum ,a) (vw-is fixnum ,b) 0) (if (<= ,a ,b) (vw-t) (vw-nil)) 0))
      (`(>= . 2) `(if (if (vw-is fixnum ,a) (vw-is fixnum ,b) 0) (if (>= ,a ,b) (vw-t) (vw-nil)) 0))
      ;; Bmult / Brem on fixnums: out of line (overflow and zero divisor go
      ;; to the generic call, which signals as GNU does).
      (`(* . 2) `(if (if (vw-is fixnum ,a) (vw-is fixnum ,b) 0) (nc_mul_fast ,a ,b) 0))
      (`(% . 2) `(if (if (vw-is fixnum ,a) (if (vw-is fixnum ,b) (/= ,b 1) 0) 0)
                     (nc_rem_fast ,a ,b) 0))
      ;; Bequal: identical words, else `wf_eqd' (the public equal's own
      ;; decision; 2 -- records, cycles, deep nesting -- takes the generic call).
      (`(equal . 2) `(if (= ,a ,b) (vw-t) (nc_equal_fast ,a ,b)))
      ;; Bmemq / Bassq / Bnth / Bnthcdr: list walks out of line.
      (`(memq . 2) `(nc_memq_fast ,a ,b))
      (`(assq . 2) `(nc_assq_fast ,a ,b))
      (`(nthcdr . 2) `(nc_nthcdr_fast ,a ,b 1))
      (`(nth . 2) `(nc_nthcdr_fast ,a ,b 0))
      ;; Stop a long or circular list at the same bound as the word helper.
      ;; A dotted tail or a closure-shaped cons needs the generic primitive.
      (`(length . 1)
       `(let* ((value ,a)
               (tag (logand value 7)))
          (cond
           ((vw-is nil value) 1)
           ((= tag (vw-tag string))
            (let* ((n (logand (ptr-read-u64 (vw-addr string value) 0) 9223372036854775807)))
              (if (< n ,(nelisp-value-width-constant lp64 :fixnum-limit))
                  (vw-fixnum-shl n) 0)))
           ((= tag (vw-tag cons))
            (if (and (vw-is vectorlike (ptr-read-u64 (vw-addr cons value) 0))
                     (= (nl_closure_shape_p value) 1))
                0
              (let* ((n 0) (cur value))
                (seq (while (and (vw-is cons cur) (<= n 65536))
                       (seq (setq cur (ptr-read-u64 (vw-addr cons cur) 8))
                            (setq n (+ n 1))))
                     (if (vw-is nil cur) (vw-fixnum-shl n) 0)))))
           ((= tag (vw-tag vectorlike))
            (if (< value 4096) 0
              (let* ((header (ptr-read-u64 (vw-addr vectorlike value) 0))
                     (n (sar header 8)))
                (if (and (= (logand header 63) 8) (>= n 0) (/= n 7))
                    (vw-fixnum-shl n) 0))))
           (t (nc_bool_length value)))))
      ;; Bmax / Bmin on two fixnums: tagged fixnum words order as their values.
      (`(max . 2) `(if (and (vw-is fixnum ,a) (vw-is fixnum ,b)) (if (< ,a ,b) ,b ,a) 0))
      (`(min . 2) `(if (and (vw-is fixnum ,a) (vw-is fixnum ,b)) (if (> ,a ,b) ,b ,a) 0))
      ((or `(aref . 2) `(aset . 3)
           `(nelisp--raw-aref . 2) `(nelisp--raw-aset . 3))
       (nelisp-cc-fxir-native--array-fast name a b c site))
      (_ nil))))

;; nativecomp N2: guarded direct calls (DESIGN 4.3, kind 3).  A call whose
;; callee is itself a harvested row J, with an argument count the row's arity
;; takes, calls the wrapper nc_d_J: when the callee's live function cell is
;; the closure the call site's cache recorded and that closure's record runs
;; nc_J, nc_J is entered directly (backtrace record, recursion budget and the
;; status protocol as `m5_fx_call_words'); anything else -- fset, advice,
;; autoload, a record switched back to the VM, a cold cache -- takes the
;; generic call, which also fills the cache.
(defvar nelisp-cc-fxir-native--row-index nil
  "Hash table NAME -> row of the rows being generated (no mutant row).")
(defvar nelisp-cc-fxir-native--direct-ids nil
  "Ids J whose wrapper nc_d_J some generated call uses.")

(defvar nelisp-cc-fxir-native--wrapper-names nil
  "The nc_d_ID wrappers the last generated source defines.")

(defconst nelisp-cc-fxir-native--direct-aliases
  '((string-match . nlre--string-match-entry) (string-match-p . nlre--string-match-p-entry)
    (match-beginning . nlre-match-beginning) (match-end . nlre-match-end)
    (match-string . nlre--match-string-entry))
  "Public names whose function cell the boot source sets to a row's closure
\(`fset' in `nelisp-standalone--reader-repl-prelude-source'): a call of the
public name may enter that row; the guard still compares the live cell and
the record, so another definition takes the generic call.")

(defun nelisp-cc-fxir-native--direct-row (name argc)
  "The row NAME's direct call with ARGC arguments may enter, or nil."
  (let ((row (and nelisp-cc-fxir-native--row-index
                  (gethash (or (cdr (assq name nelisp-cc-fxir-native--direct-aliases)) name)
                           nelisp-cc-fxir-native--row-index))))
    (when row
      (let* ((arity (nth 5 row)) (amin (nth 0 arity)) (amax (nth 1 arity)))
        (and (>= argc amin) (or (< amax 0) (<= argc amax)) (<= argc 255) row)))))

(defun nelisp-cc-fxir-native--direct-stmts (site vals argc id)
  "Statements calling row ID's wrapper on VALS staged in the window.
Answers (STMTS . RESULT-TEMP)."
  (nelisp-cc-fxir-native--frame-forms argc)
  (cl-pushnew id nelisp-cc-fxir-native--direct-ids)
  (let ((r (nelisp-cc-fxir-native--temp)))
    (cons (append
           (nelisp-cc-fxir-native--win)
           (list (cons (nelisp-cc-fxir-native--op-fallible-p :call) `(setq st ,(nelisp-cc-fxir-native--memchk
                                     `(seq ,@(let ((i 0) (f nil))
                                               (dolist (v vals) (push `(ptr-write-u64 (+ mem (* ,(+ 3 i) 8)) 0 ,v) f)
                                                       (setq i (1+ i)))
                                               (nreverse f))
                                           (,(intern (format "nc_d_%d" id)) env ,site (+ mem 24) ,argc mem oslot)))))
                 (cons nil `(setq ,r (ptr-read-u64 mem 0)))))
          r)))

(defconst nelisp-cc-fxir-native--legacy-site-rec-form
  ;; nc4: the guard as GNU's Ffuncall / funcall_general reads it
  ;; (eval.c: the symbol's function cell, a type test, the entry): the
  ;; site is the code vector's call cache [SYMBOL ...] the fx compiler
  ;; made (the install pass checked the code), so only word classes are
  ;; tested; the cache's slots 3 and 4 are written record first
  ;; (`m5_fx_funcall_site_fill'), so a cached closure equal to the live
  ;; cell means slot 4 holds its record.  Words: vector slot K at
  ;; WORD + 2 + 8K, a symbol's function cell at WORD + 18.
  ;; nc5: the guard inline in each nc_d_ID, as GNU's funcall_general is
  ;; inline in Ffuncall: no call on the path every direct call takes.
  '(if (vw-is vectorlike site)
       (let* ((gsym (ptr-read-u64 (+ site (vw-off vectorlike 8)) 0)))
         (if (if (vw-is vectorlike gsym) (>= gsym 4096) 0)
             (let* ((cell (ptr-read-u64 (+ gsym (vw-off symbol 24)) 0)))
               (if (if (= cell (vw-nil)) 0 (= cell (ptr-read-u64 (+ site (vw-off vectorlike 32)) 0)))
                   (let* ((grec (ptr-read-u64 (+ site (vw-off vectorlike 40)) 0)))
                     (if (if (vw-is vectorlike grec) (= (ptr-read-u64 (+ grec (vw-off vectorlike 64)) 0) (vw-nil)) 0)
                         (if (= (heap-read-u64 env 168) 0)
                             (if (= (logand (heap-read-u64 (+ env 112) 0) 2097152) 0)
                                 (if (= (heap-read-u64 (data-addr nl_thread_registry) 0) 0) grec
                                   (if (= (nl_sb_worker_p env) 1) 0 grec))
                               0)
                           0)
                       0))
                 0))
           0))
     0)
  "The record the call site's cache holds (slots 3 and 4, filled by
`m5_fx_site_rec'), when the symbol's live function cell is still that cached
closure, the record is not retired and neither a worker nor the
dynamic-binding mode runs (the conditions of `m5_fx_site_rec'); else 0.")

(defconst nelisp-cc-fxir-native--site-rec-form
  '(if (and (= (ptr-read-u64 env 168) 0)
            (= (logand (ptr-read-u64 env 112) 2097152) 0))
       (if (= box 0)
           LEGACY-SITE-RECORD
         ;; The same stamp and eligibility checks as m5_fx_prepared_hit.
         ;; Only a miss needs the per-object resolver.
         (if (and (= (ptr-read-u64 box 32)
                     (logior (vw-fixnum-scale-shl (ptr-read-u64 (data-addr nl_fx_mutation_epoch) 0)) (vw-fixnum-literal 0)))
                  (= (ptr-read-u64 (data-addr nl_thread_registry) 0) 0)
                  (> (ptr-read-u64 box 24) 0))
             (ptr-read-u64 box 16)
           (m5_fx_prepared_rec box env)))
     0)
  "Resolve the live closure for a native direct entry without a general callout.")

(defconst nelisp-cc-fxir-native--push-form
  ;; nc5: record_in_backtrace in place (lisp.h:3760): `nl_n4_push_words''s
  ;; hot body inline for the call's operator (the site's symbol) and its
  ;; staged words, with the same cold call for a missing state, the depth
  ;; limit and a view operator.  The 64-byte record and every reader are
  ;; unchanged.
  ;; Raw loads (`ptr-read-u64'): the state, the record and the frames
  ;; vector's data are runtime memory, never a String WORD, so the String-aware
  ;; `heap-read-u64' (an `nl_string_read64' call at offsets 0-24) is not used.
  '(let* ((bfn (ptr-read-u64 (+ site (vw-off vectorlike 8)) 0))
          (bstate (ptr-read-u64 env 176))
          (bdepth (if (= bstate 0) 32768 (ptr-read-u64 bstate 0))))
     (if (if (>= bdepth 32768) 1 (vw-is view bfn))
         (nl_n4_push_words_cold env bfn stk argc)
       (let* ((bfr (+ bstate (+ 64 (shl bdepth 6))))
              (bfd (ptr-read-u64 env 40))
              (link (ptr-read-u64 bstate 16)))
         (seq
          (ptr-write-u64 bfr 0 bfn)
          (ptr-write-u64 bfr 8 3)
          (ptr-write-u64 bfr 16 (logior 257 (shl (logand (heap-read-u64 env 112) 2097152) 3)))
          (ptr-write-u64 bfr 24 (+ (* stk 65536) argc))
          (ptr-write-u64 bfr 32 (sar (ptr-read-u64 bfd 24) 2))
          (ptr-write-u64 bfr 40 (vw-ref vectorlike bfd))
          (ptr-write-u64 bfr 56 (if (= link 0) 3 (nl_n4_cut_of_link link)))
          (ptr-write-u64 bstate 0 (+ bdepth 1))
          bfr))))
  "`nl_n4_push_words' of the direct call's record, inline.")

(defun nelisp-cc-fxir-native--wrapper (row)
  "The `defun' of nc_d_ID, the guarded direct entry of ROW's nc_ID."
  (let* ((id (nth 1 row)) (rest (nth 2 (nth 5 row)))
         ;; The record's NLOCALS word while it runs nc_ID: the fixnum -(16+ID).
         (nlw (1+ (* 4 (- -16 id))))
         (restbits (if (>= rest 0) (* 65536 (1+ rest)) 0)))
    `(defun ,(intern (format "nc_d_%d" id)) (env site stk argc resw oslot)
       (let* ((symbol (if (and (>= site 4096) (vw-is vectorlike site))
                          (ptr-read-u64 (+ site (vw-off vectorlike 8)) 0) (vw-nil)))
              (cell (if (if (and (>= symbol 4096) (vw-is symbol symbol))
                            (= (logand (ptr-read-u8 symbol (vw-off symbol 0)) 63) 4)
                          0)
                        (ptr-read-u64 (+ symbol (vw-off symbol 24)) 0) (vw-nil)))
              (box (if (and (>= cell 4096) (vw-is vectorlike cell))
                       ;; Match m5_fx_prepared_box, including its optional name bit.
                       (if (= (logand (ptr-read-u64 cell (vw-off vectorlike 0 cell)) -257) 1047) (vw-addr vectorlike cell) 0)
                     0))
              (rec ,(cl-subst nelisp-cc-fxir-native--legacy-site-rec-form
                              'LEGACY-SITE-RECORD nelisp-cc-fxir-native--site-rec-form)))
         (if (if (= rec 0) 0 (= (ptr-read-u64 (+ rec (vw-off vectorlike 16)) 0) ,nlw))
             ;; `m5_fx_callout' then `m5_fx_call_words' minus the lookups the
             ;; guard replaced: the definition kept in the caller's XW word, the
             ;; backtrace record, the recursion budget (`m5_fx_run').
             ;; nc5: the record pushed in place, and the limit below 100 is 100
             ;; without reading `max-lisp-eval-depth' (`nl_eval_depth_limit').
             (let* ((prepared-out (if (if (= box 0) 0 (>= (ptr-read-u64 box 24) 9)) -1 0))
                    (frame (seq (ptr-write-u64 (+ resw 8) 0 cell)
                                ,nelisp-cc-fxir-native--push-form))
                    (depth (ptr-read-u64 env 96))
                    (next-depth (+ depth 2))
                    (depth-status (if (< next-depth 100) 0 (nc_direct_depth_status env next-depth)))
                    (st (if (/= depth-status 0)
                            depth-status
                          (seq (ptr-write-u64 (+ env 96) 0 next-depth)
                               (let* ((status
                                       (,(intern (format "nc_%d" id)) (ptr-read-u64 (+ rec (vw-off vectorlike 8)) 0) env
                                        prepared-out 0
                                        (+ argc ,restbits) stk resw)))
                                 (ptr-write-u64 env 96 depth)
                                 status)))))
               ;; A plain success pops its backtrace record in place.
               ;; Declines, signals and flagged records use the shared exit.
               (if (if (= st -1)
                       (if (/= frame 0)
                           (if (/= (ptr-read-u64 resw 0) 0) (= (ptr-read-u8 frame 18) 0) 0)
                         0)
                     0)
                   (let* ((fstate (heap-read-u64 env 176)))
                     (seq (ptr-write-u64 fstate 0 (- (ptr-read-u64 fstate 0) 1)) 0))
                 (nc_direct_exit st env site stk argc resw oslot frame)))
           (nc_call env site stk argc resw oslot))))))

(defun nelisp-cc-fxir-native--call (n)
  "Lower (:call K ARGC ARGS...)."
  (let* ((k (nth 1 n)) (argc (nth 2 n))
         (name (pop nelisp-cc-fxir-native--callees))
         (args (nelisp-cc-fxir-native--args (nthcdr 3 n)))
         (vals (cdr args))
         (fixed (not nelisp-cc-fxir-native--live-calls))
         (fast (and fixed
                    (nelisp-cc-fxir-native--inline-fast name vals (nelisp-cc-fxir-native--cv k))))
         (nary (and fixed (null fast) (memq name '(+ -)) (>= argc 3)))
         (gkind (and fixed (null fast)
                     (cond ((and (eq name 'set) (= argc 2)) 22)
                           ((and (eq name 'symbol-value) (= argc 1)) 21))))
         (drow (and (null fast) (null gkind) (nelisp-cc-fxir-native--direct-row name argc)))
         (dsub (and (null fast) (null gkind) (null drow) (not nary)
                    (nelisp-cc-fxir-effects-direct-subr name argc))))
    (cond
     ;; N-ary + / -: GNU compiles them to chained Bplus / Bdiff
     ;; (byte-compile-variadic-numeric), which `fset' cannot redefine, so no
     ;; function guard is needed.  Arguments are already evaluated once, left to
     ;; right, into VALS; a non-fixnum or an overflowing partial result takes
     ;; the generic call on the SAME words.
     (nary
      (let* ((r (nelisp-cc-fxir-native--temp))
             (call (nelisp-cc-fxir-native--call-stmts (nelisp-cc-fxir-native--cv k) vals argc)))
        (cons (append (car args)
                      (list (cons nil (nelisp-cc-fxir-native--nary-fast name r vals))
                            (cons (nelisp-cc-fxir-native--op-fallible-p :call) `(if (= ,r -1)
                                         ,(nelisp-cc-fxir-native--block
                                           (append (car call) (list (cons nil `(setq ,r ,(cdr call))))))
                                       0))))
              r)))
     ;; nc3: Bset / Bsymbol_value (GNU opcodes, not redefinable) run the VM's
     ;; globals arm (`m5_fx_globals_run' 22 / 21) on the staged words; a case it
     ;; declines (a non-symbol: the error) takes the generic call.
     (gkind
      (nelisp-cc-fxir-native--frame-forms argc)
      (let ((r (nelisp-cc-fxir-native--temp)))
        (cons (append (car args)
                      (nelisp-cc-fxir-native--win)
                      (list (cons (nelisp-cc-fxir-native--op-fallible-p :call) `(setq st ,(nelisp-cc-fxir-native--memchk
                                                `(nc_globals env ,(nelisp-cc-fxir-native--cv k) mem oslot ,gkind
                                                             ,(nth 0 vals) ,(or (nth 1 vals) 3)))))
                            (cons nil `(setq ,r (ptr-read-u64 mem 0)))))
              r)))
     ;; Guarded direct subr call: arguments are already evaluated once, left to
     ;; right, into VALS and staged in the window; a function-cell guard (the
     ;; primitive's Subr header id) selects the primitive's directcall entry,
     ;; otherwise the generic call runs on the same staged words.
     (dsub
      (nelisp-cc-fxir-native--frame-forms argc)
      (let ((r (nelisp-cc-fxir-native--temp))
            (site (nelisp-cc-fxir-native--cv k)))
        (cons (append (car args)
                      (nelisp-cc-fxir-native--win)
                      (list (cons (nelisp-cc-fxir-native--op-fallible-p :call)
                                  `(setq st ,(nelisp-cc-fxir-native--memchk
                                              `(seq ,@(let ((i 0) (f nil))
                                                        (dolist (v vals) (push `(ptr-write-u64 (+ mem (* ,(+ 3 i) 8)) 0 ,v) f)
                                                                (setq i (1+ i)))
                                                        (nreverse f))
                                                    (if ,(nelisp-cc-fxir-native--subr-guard
                                                          site (+ 17 (plist-get dsub :id)))
                                                        (nc_dsubr_call env ,site (+ mem 24) ,argc mem oslot)
                                                      (nc_call env ,site (+ mem 24) ,argc mem oslot))))))
                            (cons nil `(setq ,r (ptr-read-u64 mem 0)))))
              r)))
     ((and (eq name 'nelisp--fx-lambda) (>= argc 2))
      (let ((call (nelisp-cc-fxir-native--call-stmts
                   (nelisp-cc-fxir-native--cv k) vals argc 'nc_make_closure)))
        (cons (append (car args) (car call)) (cdr call))))
     ((null fast)
        (let ((call (if drow
                        (nelisp-cc-fxir-native--direct-stmts (nelisp-cc-fxir-native--cv k) vals argc (nth 1 drow))
                      (nelisp-cc-fxir-native--call-stmts (nelisp-cc-fxir-native--cv k) vals argc))))
          (cons (append (car args) (car call)) (cdr call))))
     ;; nc3: a fast path that decides every case (Beq) needs no generic call.
     ;; The callee-refined effect class (`nelisp-cc-fxir-effects-call-of')
     ;; says this call is non-fallible; the statement flag reads it.
     ((eq name 'eq)
      (let ((r (nelisp-cc-fxir-native--temp)))
        (cons (append (car args)
                      (list (cons (nelisp-cc-fxir-native--call-fallible-p name)
                                  `(setq ,r ,fast))))
              r)))
     (t
      ;; Fast path inline; the generic call (the VM's own route) out of it.
      (let* ((r (nelisp-cc-fxir-native--temp))
             (call (nelisp-cc-fxir-native--call-stmts (nelisp-cc-fxir-native--cv k) vals argc)))
        (cons (append (car args)
                      (list (cons nil `(setq ,r ,fast))
                            (cons (nelisp-cc-fxir-native--op-fallible-p :call) `(if (= ,r 0)
                                         ,(nelisp-cc-fxir-native--block
                                           (append (car call) (list (cons nil `(setq ,r ,(cdr call))))))
                                       0))))
              r))))))

(defun nelisp-cc-fxir-native--inline-op (n)
  "Lower (:inline OPCODE K ARGS...), the VM's fixnum operations.
Opcodes: 4 +, 5 -, 6 <, 13 =, 14 >, 7 1+, 15 1-."
  (let* ((op (nth 1 n)) (k (nth 2 n))
         (args (nelisp-cc-fxir-native--args (nthcdr 3 n)))
         (vals (cdr args)) (a (nth 0 vals)) (b (or (nth 1 vals) 3))
         (op (if (and nelisp-cc-fxir-native--mutant (= op 6)) 14 op))
         (r (nelisp-cc-fxir-native--temp))
         (both `(if (vw-is fixnum ,a) (vw-is fixnum ,b) 0))
         (fast (pcase op
                 ;; Tagged fixnum words order as their values; 1+/1- stay in
                 ;; range below the largest / above the smallest fixnum word.
                 ((or 4 5) `(if ,both
                                (seq (setq ,r (,(if (= op 4) '+ '-) (vw-fixnum-sar ,a) (vw-fixnum-sar ,b)))
                                     (if (= (vw-fixnum-sar (vw-fixnum-scale-shl ,r)) ,r) (setq ,r (vw-fixnum-shl ,r))
                                       (setq ,r -1)))
                              (setq ,r -1)))
                 (6 `(setq ,r (if ,both (if (< ,a ,b) (vw-t) (vw-nil)) -1)))
                 (13 `(setq ,r (if ,both (if (= ,a ,b) (vw-t) (vw-nil)) -1)))
                 (14 `(setq ,r (if ,both (if (> ,a ,b) (vw-t) (vw-nil)) -1)))
                 (7 `(setq ,r (if (if (vw-is fixnum ,a) (< ,a (vw-fixnum-word-max)) 0) (+ ,a (vw-fixnum-delta 1)) -1)))
                 (15 `(setq ,r (if (if (vw-is fixnum ,a) (> ,a (vw-fixnum-word-min)) 0) (- ,a (vw-fixnum-delta 1)) -1))))))
    (nelisp-cc-fxir-native--frame-forms (length vals))
    (cons (append (car args)
                  (list (cons nil fast)
                        (cons (nelisp-cc-fxir-native--op-fallible-p :inline) `(if (= ,r -1)
                                                                                  (seq ,@(mapcar #'cdr (nelisp-cc-fxir-native--win))
                                                                                       (setq st (nc_arith env ,(nelisp-cc-fxir-native--cv k) mem oslot
                                                                                                          ,(+ op (* 256 (length vals))) ,a ,b))
                                                                                       (if (= st 0) (setq ,r (ptr-read-u64 mem 0)) 0))
                                                                                0))))
          r)))

(defun nelisp-cc-fxir-native--if (c a b)
  "Lower an `if' on node C (or a pre-lowered C) with arms A and B (nodes)."
  (let* ((lc (if (eq (car-safe c) :lowered) (cdr c) (nelisp-cc-fxir-native--lower c)))
         (la (nelisp-cc-fxir-native--lower a))
         (lb (nelisp-cc-fxir-native--lower b))
         (r (nelisp-cc-fxir-native--temp))
         (arm (lambda (l) (nelisp-cc-fxir-native--block
                           (append (car l) (list (cons nil `(setq ,r ,(cdr l)))))))))
    (cons (append (car lc)
                  (list (cons (or (nelisp-cc-fxir-native--fallible-p (car la))
                                  (nelisp-cc-fxir-native--fallible-p (car lb)))
                              `(if ,(nelisp-cc-fxir-native--truthy
                                     (cdr lc)
                                     (and (not (eq (car-safe c) :lowered)) c))
                                   ,(funcall arm la) ,(funcall arm lb)))))
          r)))

(defun nelisp-cc-fxir-native--record-type-test (node)
  "Fuse the record check and type-word read in an overlay accessor."
  (when (and (not nelisp-cc-fxir-native--live-calls)
             (memq (car nelisp-cc-fxir-native--condition-row)
                   '(overlay-start overlay-end overlay-buffer overlay-get))
             (equal (seq-take nelisp-cc-fxir-native--callees 3) '(recordp eq aref)))
    (pcase node
      (`(:and (:call ,site 1 (:slot ,slot))
              (:call ,_ 2 (:call ,_ 2 (:slot ,slot2) (:const ,index))
                     (:const ,type)))
       (when (= slot slot2)
         (let* ((obj (nelisp-cc-fxir-native--local slot))
                ;; Lower the original test to consume the three call sites,
                ;; and retain it for unusual words or a redefined predicate.
                (fallback (nelisp-cc-fxir-native--if
                           (nth 1 node) (nth 2 node) '(:nil)))
                (r (nelisp-cc-fxir-native--temp)))
           (cons
            (list
             (cons t
                   `(if (and (vw-is vectorlike-only ,obj) (>= ,obj 4096)
                             (= ,(nelisp-cc-fxir-native--cv index) 1)
                             ,(nelisp-cc-fxir-native--subr-guard
                               (nelisp-cc-fxir-native--cv site) 143))
                        (setq ,r
                              (if (= (logand (ptr-read-u8 (vw-addr vectorlike-only ,obj) 0) 63) 12)
                                  (let* ((actual (ptr-read-u64 (vw-addr vectorlike-only ,obj) 8))
                                         (expected ,(nelisp-cc-fxir-native--cv type)))
                                    ,(nelisp-cc-fxir-native--inline-fast 'eq '(actual expected)))
                                (vw-nil)))
                      ,(nelisp-cc-fxir-native--value-block fallback r))))
            r)))))))

(defun nelisp-cc-fxir-native--value-block (low r)
  "One form running LOW's statements, then R set to its value."
  (nelisp-cc-fxir-native--block (append (car low) (list (cons nil `(setq ,r ,(cdr low)))))))

;; nativecomp N3: handlers.  A failing call leaves ST non-zero and the
;; statements after it are skipped up to the end of the region's block, so
;; the region's handler is the code right after that block: no handler
;; stack, as the regions nest statically (the VM's frames, `m5_fx_run_body'
;; ops 22-27, are this nesting made dynamic).  What a landing does is the
;; VM's: a catch matches a throw to its tag (`nc_catch_match'), a
;; condition-case clause a signal of its conditions, an unwind-protect keeps
;; the exit across its cleanup; the bindings made inside the region are
;; undone first (the static count `--nbd' at the region's start).  A catch
;; also registers a node on the catch chain, in three words of the window,
;; so `throw' finds it.  Callees are lowered in the order
;; `nelisp-nc--callees' walks them.
(defun nelisp-cc-fxir-native--handler (n)
  "Lower a handler node N (:catch :throw :condition-case :unwind-protect)."
  (let ((depth (unless (eq (car n) :throw) (nelisp-cc-fxir-native--temp))))
    (pcase (car n)
      (:throw
       (let ((args (nelisp-cc-fxir-native--args (cdr n))))
         (cons (append (car args)
                       (list (cons (nelisp-cc-fxir-native--op-fallible-p :throw) `(setq st (nl_ct_throw_words env ,(nth 0 (cdr args)) ,(nth 1 (cdr args)))))))
               3)))
      (:catch
       (let* ((lt (nelisp-cc-fxir-native--hold (nelisp-cc-fxir-native--lower (nth 1 n))))
              (lb (nelisp-cc-fxir-native--lower (nth 2 n)))
              (r (nelisp-cc-fxir-native--temp))
              (node `(+ mem (* (+ cbase ,(* 3 nelisp-cc-fxir-native--ncatch)) 8))))
         (setq nelisp-cc-fxir-native--ncatch (1+ nelisp-cc-fxir-native--ncatch))
         (cons (append (car lt)
                       (nelisp-cc-fxir-native--win)
                       (list (cons (nelisp-cc-fxir-native--op-fallible-p :catch) `(seq (setq ,depth (vw-fixnum-shl nb))
                                                                                       (nc_catch_push env ,node ,(cdr lt))
                                                                                       ,(nelisp-cc-fxir-native--value-block lb r)
                                                                                       (nc_catch_pop env ,node)
                                                                                       (if (> st 0)
                                                                                           (if (= (nc_catch_match ,node) 1)
                                                                                               (seq (setq nb (nc_unbind_to env nb (vw-fixnum-sar ,depth)))
                                                                                                    (setq ,r (nl_ct_caught_word (nl_exit_val_w) 0))
                                                                                                    (setq st 0))
                                                                                             0)
                                                                                         0)))))
               r)))
      (:condition-case
       (let* ((vs (nth 1 n))
              (var (and vs (nelisp-cc-fxir-native--local vs)))
              (lb (nelisp-cc-fxir-native--lower (nth 2 n)))
              (ls (and (nth 3 n) (nelisp-cc-fxir-native--lower (nth 3 n))))
              (hs (mapcar (lambda (c) (cons (car c) (nelisp-cc-fxir-native--lower (nth 1 c))))
                          (nthcdr 4 n)))
              (r (nelisp-cc-fxir-native--temp))
              (saved (nelisp-cc-fxir-native--temp))
              (chain 0))
         (dolist (h (reverse hs))
           (setq chain
                 `(if (= (nc_cc_match env ,(nelisp-cc-fxir-native--cv (car h))) 1)
                      (seq (setq nb (nc_unbind_to env nb (vw-fixnum-sar ,depth)))
                           (setq st 0)
                           ,(if var `(setq ,var (m5_fx_exit_condition 0 0)) '(m5_fx_exit_condition 0 0))
                           ,(nelisp-cc-fxir-native--value-block (cdr h) r))
                    ,chain)))
         (cons (list (cons (nelisp-cc-fxir-native--op-fallible-p :condition-case) `(seq (setq ,depth (vw-fixnum-shl nb))
                                                                                        ;; While handlers are armed the clauses hide the
                                                                                        ;; body's errors from an outer `handler-bind'.
                                                                                        ;; One entry a clause; restoring the first
                                                                                        ;; push's old stack drops them all.
                                                                                        (if (= (ptr-read-u64 (data-addr nl_sig_armed) 0) 0)
                                                                                            (setq ,saved (vw-nil))
                                                                                          (seq (setq ,saved ,(if hs `(nl_sig_enter env ,(nelisp-cc-fxir-native--cv (car (car hs)))) '(vw-nil)))
                                                                                               ,@(mapcar (lambda (h) `(nl_sig_enter env ,(nelisp-cc-fxir-native--cv (car h))))
                                                                                                         (cdr hs))
                                                                                               0))
                                                                                        ,(nelisp-cc-fxir-native--value-block lb r)
                                                                                        (if (= ,saved (vw-nil)) 0 (nl_sig_leave env ,saved))
                                                                                        (if (= st 0)
                                                                                            ,(if ls
                                                                                                 `(seq ,(if var `(setq ,var ,r) 0)
                                                                                                       ,(nelisp-cc-fxir-native--value-block ls r))
                                                                                               0)
                                                                                          (if (> st 0) ,chain 0)))))
               r)))
      (:unwind-protect
       (let* ((lb (nelisp-cc-fxir-native--lower (nth 1 n)))
              (lc (nelisp-cc-fxir-native--lower (nth 2 n)))
              (r (nelisp-cc-fxir-native--temp))
              (rc (nelisp-cc-fxir-native--temp)) (fl (nelisp-cc-fxir-native--temp))
              (tg (nelisp-cc-fxir-native--temp)) (vl (nelisp-cc-fxir-native--temp)))
         (cons (list (cons (nelisp-cc-fxir-native--op-fallible-p :unwind-protect) `(seq (setq ,depth (vw-fixnum-shl nb))
                                                                                        ,(nelisp-cc-fxir-native--value-block lb r)
                                                                                        (if (> st 0)
                                                                                            (seq (setq ,rc (vw-fixnum-shl st))
                                                                                                 (setq ,fl (vw-fixnum-shl (heap-read-u64 268435472 0)))
                                                                                                 (setq ,tg (nl_exit_tag_w))
                                                                                                 (setq ,vl (nl_exit_val_w))
                                                                                                 (setq nb (nc_unbind_to env nb (vw-fixnum-sar ,depth)))
                                                                                                 (setq st 0))
                                                                                          (setq ,rc 1))
                                                                                        ,(nelisp-cc-fxir-native--block (car lc))
                                                                                        (if (= st 0)
                                                                                            (if (= ,rc 1) 0
                                                                                              (seq (nc_exit_put ,tg ,vl (vw-fixnum-sar ,fl))
                                                                                                   (setq st (vw-fixnum-sar ,rc))))
                                                                                          0))))
               r))))))

(defun nelisp-cc-fxir-native--lower (n)
  "Lower fxir node N to (STMTS . VALUE)."
  (pcase (car n)
    (:const (cons nil (nelisp-cc-fxir-native--cv (nth 1 n))))
    (:slot (cons nil (nelisp-cc-fxir-native--local (nth 1 n))))
    (:varref
     (let ((r (nelisp-cc-fxir-native--temp)))
       (nelisp-cc-fxir-native--frame-forms 0)
       (cons (append (butlast (nelisp-cc-fxir-native--win))
                     (list (cons (nelisp-cc-fxir-native--op-fallible-p :varref) `(setq st ,(nelisp-cc-fxir-native--memchk
                                                                                            `(wf_bytecode_w_varref env ,(nelisp-cc-fxir-native--cv (nth 1 n)) mem 0))))
                           (cons nil `(setq ,r (ptr-read-u64 mem 0)))))
             r)))
    (:alias
     (let ((r (nelisp-cc-fxir-native--temp)))
       (nelisp-cc-fxir-native--frame-forms 0)
       (cons (append (butlast (nelisp-cc-fxir-native--win))
                     (list (cons (nelisp-cc-fxir-native--op-fallible-p :alias) `(setq st ,(nelisp-cc-fxir-native--memchk
                                                                                           `(m5_fx_alias_ref ,(nelisp-cc-fxir-native--cv (nth 1 n)) env mem 0))))
                           (cons nil `(setq ,r (ptr-read-u64 mem 0)))))
             r)))
    (:setslot
     (let ((l (nelisp-cc-fxir-native--lower (nth 2 n))) (v (nelisp-cc-fxir-native--local (nth 1 n))))
       (cons (append (car l) (list (cons nil `(setq ,v ,(cdr l))))) v)))

    (:late-ref
     (let* ((slot (nelisp-cc-fxir-native--local (nth 1 n)))
            (name (nelisp-cc-fxir-native--cv (nth 2 n)))
            (window (nelisp-cc-fxir-native--win))
            (r (nelisp-cc-fxir-native--temp)))
       (cons (list (cons (nelisp-cc-fxir-native--op-fallible-p :late-ref) `(if (= ,slot 2)
                                                                               (seq ,@(mapcar #'cdr window)
                                                                                    (setq st ,(nelisp-cc-fxir-native--memchk
                                                                                               `(nc_late_varref env ,name mem)))
                                                                                    (if (= st 0) (setq ,r (ptr-read-u64 mem 0)) 0))
                                                                             (setq ,r ,(if (nth 3 n) `(nl_cons_cdr_word ,slot) slot)))))
             r)))
    (:late-set
     (let* ((slot (nelisp-cc-fxir-native--local (nth 1 n)))
            (value (nelisp-cc-fxir-native--hold (nelisp-cc-fxir-native--lower (nth 2 n))))
            (v (cdr value))
            (name (nelisp-cc-fxir-native--cv (nth 3 n))))
       (cons (append (car value)
                     (list (cons (nelisp-cc-fxir-native--op-fallible-p :late-set) `(if (= ,slot 2)
                                                                                       (setq st (nc_late_varset env ,name ,v))
                                                                                     ,(if (nth 4 n)
                                                                                          `(seq (wf_dirty_fx_cdr ,slot)
                                                                                                (ptr-write-u64 (vw-addr cons ,slot) 8 (nl_word_canon ,v)))
                                                                                        `(setq ,slot ,v))))))
             v)))
    (:late-special-p
     (let ((slot (nelisp-cc-fxir-native--local (nth 1 n))) (r (nelisp-cc-fxir-native--temp)))
       (cons (list (cons nil `(setq ,r (if (= ,slot 2) (vw-t) (vw-nil))))) r)))
    (:seq
     (let ((stmts nil) (val (nelisp-value-layout-constant :nil)) (rest (cdr n)))
       (while rest
         (let ((l (nelisp-cc-fxir-native--lower (car rest))))
           (setq stmts (append stmts (car l)) val (cdr l)))
         (setq rest (cdr rest)))
       (cons stmts val)))
    (:prog1
     (let* ((first (nelisp-cc-fxir-native--hold (nelisp-cc-fxir-native--lower (nth 1 n))))
            (stmts (car first)))
       (dolist (x (nthcdr 2 n))
         (setq stmts (append stmts (car (nelisp-cc-fxir-native--lower x)))))
       (cons stmts (cdr first))))
    (:if (nelisp-cc-fxir-native--if (nth 1 n) (nth 2 n) (nth 3 n)))
    (:and
     (or (nelisp-cc-fxir-native--record-type-test n)
         (cond ((null (cdr n)) (cons nil (nelisp-value-layout-constant :t)))
               ((null (cddr n)) (nelisp-cc-fxir-native--lower (nth 1 n)))
               (t (nelisp-cc-fxir-native--if (nth 1 n) (cons :and (cddr n)) '(:nil))))))
    (:or
     (cond ((null (cdr n)) (cons nil (nelisp-value-layout-constant :nil)))
           ((null (cddr n)) (nelisp-cc-fxir-native--lower (nth 1 n)))
           (t (let* ((l (nelisp-cc-fxir-native--hold (nelisp-cc-fxir-native--lower (nth 1 n))))
                     (v (cdr l)))
                (nelisp-cc-fxir-native--if (cons :lowered l) (list :value v) (cons :or (cddr n)))))))
    (:nil (cons nil (nelisp-value-layout-constant :nil)))
    (:value (cons nil (nth 1 n)))
    (:while
     (let* ((lc (nelisp-cc-fxir-native--lower (nth 1 n)))
            (lb (nelisp-cc-fxir-native--lower (nth 2 n)))
            ;; Nothing of the test runs once the body has failed.
            (cond-form `(if (= st 0)
                            ,(nelisp-cc-fxir-native--block
                              (append (car lc)
                                      (list (cons nil `(if (= st 0)
                                                           ,(nelisp-cc-fxir-native--truthy
                                                             (cdr lc) (nth 1 n))
                                                         0)))))
                          0))
            ;; GNU's Bgoto back-edge safepoint, as the VM's backward jump.
            (body (nelisp-cc-fxir-native--block
                   (append (car lb)
                           (list (cons nil '(if (< (heap-read-u64 (data-addr nl_gc_until) 0) 0)
                                                (wf_bytecode_poll) 0)))))))
       (cons (list (cons (or (nelisp-cc-fxir-native--fallible-p (car lc))
                             (nelisp-cc-fxir-native--fallible-p (car lb)))
                         `(while ,cond-form ,body)))
             3)))
    (:let
     (let* ((bindings (nth 1 n))
            (nspec (nth 3 n))
            (depth (and (assq :late-bind bindings) (nelisp-cc-fxir-native--temp)))
            (stmts (when depth
                     (list (cons nil `(setq ,depth (vw-fixnum-shl nb)))))))
       (dolist (it bindings)
         (let* ((l (nelisp-cc-fxir-native--lower (nth 2 it)))
                (v (cdr l)))
           (setq stmts
                 (append stmts (car l)
                         (pcase (car it)
                           (:store
                            (list (cons (nelisp-cc-fxir-native--op-fallible-p :store)
                                        `(setq ,(nelisp-cc-fxir-native--local (nth 1 it)) ,v))))
                           (:varbind
                            (list (cons (nelisp-cc-fxir-native--op-fallible-p :varbind)
                                        `(setq st (wf_bytecode_varbind env ,(nelisp-cc-fxir-native--cv (nth 1 it)) ,v)))
                                  (cons nil '(setq nb (+ nb 1)))))
                           (:late-bind
                            (let ((slot (nelisp-cc-fxir-native--local (nth 1 it)))
                                  (name (nelisp-cc-fxir-native--cv (nth 3 it)))
                                  (init (if (nth 4 it) `(nl_cons_cdr_word ,v) v)))
                              ;; Read the live declared_special bit of a symbol object inline: a
                              ;; symbol object whose low six flag bits are 4 and whose bit
                              ;; is clear is lexical at once, so a `defvar' run by any callee
                              ;; is seen and no call is made.  Anything else (special, other
                              ;; kinds such as 16) takes the shared test.  Kept small: the
                              ;; units have a size bound.
                              (list (cons (nelisp-cc-fxir-native--op-fallible-p :late-bind)
                                          `(if (if (= (logand (if (vw-is vectorlike ,name) (ptr-read-u64 (vw-addr vectorlike ,name) 0) 0) 16447) 4)
                                                   1
                                                 (= (nc_late_special_p env ,name) 0))
                                               (setq ,slot ,v)
                                             (seq (setq st (nc_late_varbind env ,name ,init))
                                                  (if (= st 0)
                                                      (seq (setq ,slot 2) (setq nb (+ nb 1)))
                                                    0))))))))))))
       (let ((body (nelisp-cc-fxir-native--lower (nth 2 n))))
         (if (and (null depth) (= nspec 0))
             (cons (append stmts (car body)) (cdr body))
           (let ((held (nelisp-cc-fxir-native--hold body)))
             (cons (append stmts (car held)
                           (list (cons nil
                                       (if depth
                                           ;; Call only when a binding was made.
                                           `(if (> nb (vw-fixnum-sar ,depth))
                                                (setq nb (nc_unbind_to env nb (vw-fixnum-sar ,depth)))
                                              0)
                                         `(seq (nc_unbind_n env ,nspec)
                                               (setq nb (- nb ,nspec)))))))
                   (cdr held)))))))
    (:call (nelisp-cc-fxir-native--call n))
    (:inline (nelisp-cc-fxir-native--inline-op n))
    ((or :catch :throw :condition-case :unwind-protect)
     (nelisp-cc-fxir-native--handler n))
    (_ (error "fxir-native: bad node %S" n))))

(defvar nelisp-cc-fxir-native--word-only nil
  "Generate rows for the opt-in native value ABI preparation unit.")

(defun nelisp-cc-fxir-native--defun (row &optional body-factory)
  "Generate nc_ID for ROW, optionally replacing only its lowered body.
BODY-FACTORY receives the original lowering after frame sizing facts are set."
  (when nelisp-cc-fxir-native-diagnostics
    (require 'nelisp-cc-fxir-analysis)
    (funcall nelisp-cc-fxir-native-diagnostic-function
             (nelisp-cc-fxir-analysis-row row)))
  (let* ((id (nth 1 row)) (nlocals (max 0 (nth 2 row)))
         (condition-snapshot
          (and nelisp-cc-fxir-native-condition-facts
               (not body-factory)
               (nelisp-cc-fxir-native--condition-snapshot row)))
         (nelisp-cc-fxir-native--condition-row row)
         (nelisp-cc-fxir-native--condition-syntax
          (plist-get condition-snapshot :syntax))
         (nelisp-cc-fxir-native--condition-hash
          (plist-get condition-snapshot :hash))
         (nelisp-cc-fxir-native--condition-sites
          (plist-get condition-snapshot :sites))
         (arity (nth 5 row)) (amin (nth 0 arity)) (amax (nth 1 arity)) (rest (nth 2 arity))
         ;; Fixed parameters: the locals before &rest, else MAX of them.
         (nfixed (if (>= rest 0) rest amax))
         (nelisp-cc-fxir-native--temps nil)
         (nelisp-cc-fxir-native--callees (copy-sequence (nth 3 row)))
         (nelisp-cc-fxir-native--maxargc 0)
         (nelisp-cc-fxir-native--uses-window nil)
         (nelisp-cc-fxir-native--ncatch 0)
         (body (nelisp-cc-fxir-native--lower (nth 1 (nth 4 row))))
         (emitted-body (if body-factory (funcall body-factory body) body))
         (poff (+ 3 nelisp-cc-fxir-native--maxargc))
         ;; nativecomp N3: the catch nodes follow the parameter words.
         (cbase (+ poff nfixed))
         (fsize (+ cbase (* 3 nelisp-cc-fxir-native--ncatch)))
         (locals (let ((l nil)) (dotimes (i nlocals) (push (list (nelisp-cc-fxir-native--local i) (nelisp-value-layout-constant :nil)) l)) (nreverse l)))
         (temps (mapcar (lambda (v) (list v (nelisp-value-layout-constant :nil))) (reverse nelisp-cc-fxir-native--temps)))
         (entry
          (append
           ;; Eager window (`--eager'): reserved before anything else runs.
           (when (and nelisp-cc-fxir-native--eager nelisp-cc-fxir-native--uses-window)
             (list (cons t '(seq (setq mem (nc_enter env fsize))
                                 (if (= mem 0) (setq st -4) (setq oslot (+ mem fbytes)))))))
           ;; &rest: the remaining arguments as a fresh list (`m5_fx_run_body').
           (when (>= rest 0)
             (list (cons nil `(if (> n ,rest)
                                  (setq ,(nelisp-cc-fxir-native--local rest)
                                        ,(let ((words `(m5_fx_slot_list (+ argw (* ,rest 8)) (- n ,rest))))
                                           (if nelisp-cc-fxir-native--word-only words
                                             `(if (/= argw 0) ,words
                                                (m5_fx_list_copy (nc_nthcdr args ,rest) 0)))))
                                0))))
           ;; A list of arguments (the apply route): its words into the window.
           (when (and (> nfixed 0) (not nelisp-cc-fxir-native--word-only))
             (list (cons t `(if (= argw 0)
                                (seq ,nelisp-cc-fxir-native--ensure
                                     (if (= mem 0) (setq st -4)
                                       (setq argw (nc_list_words args (+ mem (* ,poff 8)) (if (< n ,nfixed) n ,nfixed)))))
                              0))))
           (let ((f nil))
             (dotimes (i nfixed)
               (let ((set `(setq ,(nelisp-cc-fxir-native--local i) (ptr-read-u64 argw (* ,i 8)))))
                 ;; Required parameters always arrive (the caller checked the arity).
                 (push (cons nil (if (< i amin) set `(if (> n ,i) ,set 0))) f)))
             (nreverse f))))
         (form
          `(defun ,(intern (format "nc_%d" id)) (code env out args nparams argw wout)
             ;; ENTRY-CHECK first: a decline (-3) happens before any effect.
             ;; nc5: GNU's frame push -- nil (no lexical name to watch) answers
             ;; without the call, and the main thread's root mark and release
             ;; are the stack top itself (`nl_root_mark' / `nl_root_release').
             (let* ((base (+ (nl_word_payload code) 8)))
             ;; A prepared caller passes OUT=-1 with its live result word
             ;; in WOUT. The prepared epoch protects the validated guard.
             (if (if (= out -1) 0
                   (let* ((ec (ptr-read-u64 base 8)))
                     (if (vw-is nil ec) 0
                       (if (if (vw-is vectorlike ec)
                               (let* ((ecell (ptr-read-u64 (+ ec (vw-off vectorlike 8)) 0)))
                                 (if (vw-is vectorlike ecell)
                                     (= (ptr-read-u64 (+ ecell (vw-off vectorlike 8)) 0) (ptr-read-u64 (+ ec (vw-off vectorlike 16)) 0))
                                   0))
                             0)
                           0
                         (/= (nc_entry_check ec env) 0)))))
                 -3
               (let* ((mark (if (= (heap-read-u64 (data-addr nl_thread_registry) 0) 0)
                                (heap-read-u64 (data-addr nl_rootstack_top) 0)
                              (nl_root_mark env)))
                      (n (logand nparams 65535))
                      (mem 0) (oslot 0) (st 0) (nb 0)
                      ,@locals ,@temps)
                 (seq
                  ,(nelisp-cc-fxir-native--block
                    (append entry (car emitted-body)
                            (list (cons nil
                                        (if nelisp-cc-fxir-native--word-only
                                            `(ptr-write-u64 wout 0 ,(cdr emitted-body))
                                          `(if (= wout 0)
                                               (nl_abi_word_to_rc ,(cdr emitted-body) out)
                                             (ptr-write-u64 wout 0 ,(cdr emitted-body))))))))
                  ;; One exit: bindings still held (a call failed) are undone.
                  (if (> nb 0) (nc_unbind_n env nb) 0)
                  (if (= (heap-read-u64 (data-addr nl_thread_registry) 0) 0)
                      (ptr-write-u64 (data-addr nl_rootstack_top) 0 mark)
                    (nl_root_release env mark))
                  (if (= st 0) -1 (if (= st -4) (wf_bytecode_root_exhausted) st)))))))))
    (ignore amax)
    (if (and condition-snapshot
             (not (equal (nth 4 row) nelisp-cc-fxir-native--condition-syntax)))
        ;; A changed row has no provenance contract; keep the plain lowering.
        (let ((nelisp-cc-fxir-native-condition-facts nil))
          (nelisp-cc-fxir-native--defun row body-factory))
      (cl-subst (logand (+ (* fsize 8) 31) -32) 'fbytes
                (cl-subst cbase 'cbase
                          (cl-subst fsize 'fsize
                                    form))))))

(defun nelisp-cc-fxir-native--dispatch (ids lo hi)
  "Build a row-address resolver over sorted IDS in index range LO..HI."
  (if (= lo hi)
      `(if (= id ,(nth lo ids))
           (addr-of ,(intern (format "nc_%d" (nth lo ids))))
         0)
    (let ((mid (/ (+ lo hi 1) 2)))
      `(if (< id ,(nth mid ids))
           ,(nelisp-cc-fxir-native--dispatch ids lo (1- mid))
         ,(nelisp-cc-fxir-native--dispatch ids mid hi)))))

(defconst nelisp-cc-fxir-native--shared-source
  `((defun nc_readonly_leaf_ok (env)
      (and (= (logand (ptr-read-u64 env 112) 2097152) 0)
           (/= (ptr-read-u64 (data-addr nl_prof_state) 8) env)
           (let* ((state (ptr-read-u64 env 176)))
             (and (/= state 0) (< (ptr-read-u64 state 0) 32768)))))
    (defun nc_truthy_slow (w) (if (= (nl_val_tag w) 0) 0 1))
    ;; nativecomp N3 handlers (`nelisp-cc-fxir-native--handler').  A catch
    ;; node is three window words in `nl_ct_active_prepare_w''s layout: the
    ;; fixnum 0, the previous node, the tag.
    (defun nc_catch_push (env node tag)
      (seq (ptr-write-u64 node 0 1)
           (ptr-write-u64 (+ node 8) 0 (ptr-read-u64 (nl_ct_head_slot env) 0))
           (ptr-write-u64 (+ node 16) 0 tag)
           (ptr-write-u64 (nl_ct_head_slot env) 0 node)
           0))
    (defun nc_catch_pop (env node)
      (seq (ptr-write-u64 (nl_ct_head_slot env) 0 (ptr-read-u64 (+ node 8) 0)) 0))
    ;; 1 when the pending exit is a throw to NODE's tag.
    (defun nc_catch_match (node)
      (if (= (heap-read-u64 268435472 0) 2)
          (nl_ct_tag_eq_w (nl_exit_tag_w) (ptr-read-u64 (+ node 16) 0))
        0))
    ;; 1 when the pending exit is a signal SPEC's conditions match.
    (defun nc_cc_match (env spec)
      (if (= (heap-read-u64 268435472 0) 1)
          (wf_bytecode_condition_matches env (nl_exit_tag_w) spec)
        0))
    ;; Undo the dynamic bindings above D of the NB held; answers the count left.
    (defun nc_unbind_n (env n)
      (wf_bytecode_unbind (+ env 32) n))
    (defun nc_unbind_to (env nb d)
      (if (> nb d) (seq (nc_unbind_n env (- nb d)) d) nb))
    (defun nc_entry_check (guard env)
      (m5_fx_entry_check guard env))
    ;; Keep relocations to the runtime in one place. A late local can be
    ;; read many times in one row, though the dynamic arm usually stays cold.
    (defun nc_late_varref (env name dst)
      (wf_bytecode_w_varref env name dst 0))
    (defun nc_late_varset (env name val)
      (bf_set_dynamic_value env name val))
    ;; Late bindings are explicit in the harvested IR. Read the live bit
    ;; for symbol objects so a defvar executed after harvest is still seen.
    ;; Views and old symbol records retain the evaluator's lookup.
    (defun nc_late_special_p (env name)
      (if (vw-is symbol name)
          (let* ((flags (ptr-read-u64 (vw-addr symbol name) 0))
                 (kind (logand flags 63)))
            (if (if (= kind 4) 1 (= kind 16))
                (if (= (logand flags 16384) 0) 0 1)
              (bf_declared_special_p env name)))
        (bf_declared_special_p env name)))
    (defun nc_late_varbind (env name val)
      (wf_bytecode_varbind env name val))
    ;; Put a kept exit back (`nl_exit_restore' from words).
    (defun nc_exit_put (tag val flag)
      (seq (ptr-write-u64 (data-addr nl_exit_values) 0 tag)
           (ptr-write-u64 (+ (data-addr nl_exit_values) 8) 0 val)
           (ptr-write-u64 268435472 0 flag)
           0))

    ;; The generic call of the call-site cache (or symbol) SITE on the ARGC
    ;; words at STK, result word in RESW: the VM's CALL (`m5_fx_run_body'
    ;; op 16) -- a primitive Subr directly, else `m5_fx_callout'.  OSLOT is
    ;; the activation's reserved Sexp view slot.
    ;; nativecomp N2: a native subr with a directcall id is called on the
    ;; staged words (`nl_directcall_invoke', the byte-code VM's Bcall route,
    ;; GNU funcall_subr), not through the call-out's argument list.
    ;; FN and HEADER were read from the live function cell. Use the packed
    ;; descriptor before the argument-array entry, as the resolved FX call
    ;; does. A decline from one entry must reach the next entry only once.
    (defun nc_boxed_subr_call (env sym fn header stk argc resw)
      (let* ((lo (logand (shr header 8) 255))
             (max (logand (shr header 24) 255))
             (direct 2))
        (seq
         (if (< (ptr-read-u64 (data-addr nl_gc_until) 0) 0) (wf_bytecode_poll) 0)
         (if (/= (logand (ptr-read-u64 env 112) 2097152) 0)
             (setq direct (nl_subr_mode_leaf env header stk argc resw)) 0)
         (if (and (= direct 2) (/= lo 0) (/= lo 17)
                  (<= argc 255) (>= argc (logand (shr header 16) 255))
                  (or (= max 127) (<= argc max)))
             (setq direct (nl_directcall_invoke_id fn sym stk argc env resw (- lo 17))) 0)
         (if (/= direct 2) direct
           (let* ((p (shr header 33))
                  (st (if (= p 0) -3 (m5_fx_subr_prim2_desc env p stk argc resw))))
             (if (/= st -3) st
               (m5_fx_subr_argv env sym fn stk argc argc resw)))))))
    ;; The shallow path has a minimum limit of 100. Deeper calls read
    ;; the live limit and signal through the same evaluator entry.
    (defun nc_direct_depth_status (env depth)
      (let* ((limit (nl_eval_depth_limit env depth)))
        (if (>= depth limit)
            (nelisp_eval_call_stash_excessive_lisp_nesting env limit)
          0)))
    ;; A declined entry has performed no effects. Pop the staged record
    ;; before the ordinary callout, as on a miss. Other slow exits retain
    ;; the VM's signal and debug-on-exit handling.
    (defun nc_direct_exit (st env site stk argc resw oslot frame)
      (if (= st -3)
          (seq (nl_n4_finish_w (vw-exit) env 0 frame)
               (nc_call env site stk argc resw oslot))
        (m5_fx_call_words_done st env oslot resw frame 0)))
    ;; Resolve the caller's live function cell once. The immutable Subr
    ;; descriptor and the closure's checked preparation select their entries
    ;; on the same rooted operand words. The generic resolver owns declines.
    (defun nc_call (env site stk argc resw oslot)
      (let* ((sym (nc_site_sym site))
             (fn (if (= sym 0) 0 (ptr-read-u64 (vw-addr symbol sym) 24)))
             (cls (logand fn 7))
             (header (if (and (vw-class-is vectorlike cls fn) (>= fn 4096))
                         (ptr-read-u64 (vw-addr vectorlike fn) 0) 0))
             (kind (logand header 63))
             (status
              (cond
               ((= kind 20)
                (nc_boxed_subr_call env sym fn header stk argc resw))
               ((= cls (vw-tag cons)) (m5_fx_subr_direct env sym fn stk argc argc resw))
               ((= kind 4)
                ;; Match the VM's one-hop Subr alias. The original symbol
                ;; names the call in backtraces; other aliases use resolution.
                (let* ((target (ptr-read-u64 fn (vw-off symbol 24))))
                  (if (vw-is cons target)
                      (m5_fx_subr_direct env sym target stk argc argc resw)
                    (m5_fx_call_subr_resolved env sym target stk argc resw))))
               ((and (or (= kind 23) (= kind 17))
                     (= (ptr-read-u64 env 168) 0)
                     (= (ptr-read-u64 (data-addr nl_thread_registry) 0) 0)
                     (>= (ptr-read-u64 (data-addr nl_gc_until) 0) 0))
                (m5_fx_native_callout_prepared fn sym stk argc env resw))
               (t -3))))
        (if (/= status -3) status
          (let* ((slow
                  (cond
                   ((= kind 20)
                    (seq
                     (if (< (ptr-read-u64 (data-addr nl_gc_until) 0) 0) (wf_bytecode_poll) 0)
                     (let* ((d (if (= (logand header 65280) 0) 2
                                 (nl_directcall_invoke fn sym stk argc env resw))))
                       (if (/= d 2) d
                         (if (= (nl_sb_worker_p env) 1) -5
                           (nc_desc_call env site sym fn stk argc resw oslot))))))
                   ((and (= cls (vw-tag cons)) (= (nl_sb_worker_p env) 0))
                    (seq
                     (if (< (ptr-read-u64 (data-addr nl_gc_until) 0) 0) (wf_bytecode_poll) 0)
                     (nc_builtin_call env site sym fn stk argc resw oslot 0)))
                   (t -5))))
            (if (/= slow -5) slow
              (m5_fx_callout env site stk argc argc resw (+ resw 8) oslot 0))))))
    ;; SLOT holds the nascent environment and then the closure tail, rooted
    ;; in this call's result word across every allocation.
    (defun nc_make_closure (env site stk argc slot oslot)
      (let* ((template (ptr-read-u64 stk 0))
             (i 2) (usable 0))
        (seq
         ;; Only compiler-emitted constructor sites have capture metadata.
         (if (if (= (nl_val_tag site) 8) (= (nl_vector_length site) 6) 0)
             (if (= (nl_val_tag template) 8)
                 (setq usable (= (nl_vector_length template) 5))
               0)
           0)
         (while (if (= usable 1) (< i argc) 0)
           (seq
            (setq usable (= (nl_val_tag (ptr-read-u64 stk (* i 8))) 7))
            (setq i (+ i 1))))
         (if (= usable 0) (nc_call env site stk argc slot oslot)
           (let* ((layout (nl_vector_slot_word template 2))
                  (tail (nl_vector_slot_word template 3))
                  (symbol (nl_vector_slot_word template 4)))
             (seq
              (if (< (heap-read-u64 (data-addr nl_gc_until) 0) 0) (wf_bytecode_poll) 0)
              (ptr-write-u64 slot 0 (vw-nil))
              (while (= (nl_val_tag layout) 7)
                (let* ((entry (nl_cons_car_word layout))
                       (cell (if (vw-is fixnum entry)
                                 (ptr-read-u64 stk (* (+ 2 (vw-fixnum-sar entry)) 8))
                               entry)))
                  (seq
                   (ptr-write-u64 slot 0
                                  (nelisp_cons_construct_w cell (ptr-read-u64 slot 0) 0))
                   (setq layout (nl_cons_cdr_word layout)))))
              (ptr-write-u64 slot 0 (nelisp_cons_construct_w (ptr-read-u64 slot 0) tail 0))
              (ptr-write-u64 slot 0 (nelisp_cons_construct_w symbol (ptr-read-u64 slot 0) 0))
              (ptr-write-u64 slot 0 (nl_cl_wrap (ptr-read-u64 slot 0)))
              0))))))
    ;; The call site's symbol, from its cache [SYMBOL ...] or the site itself;
    ;; 0 unless it is an interned symbol object (whose function cell is +24).
    (defun nc_site_sym (site)
      (let* ((s (if (vw-is vectorlike site)
                    (if (< site 4096) 0
                      (if (= (logand (ptr-read-u64 (vw-addr vectorlike site) 0) 63) 8) (ptr-read-u64 (vw-addr vectorlike site) 8) site))
                  0)))
        (if (vw-is symbol s)
            (if (< s 4096) 0 (if (= (logand (ptr-read-u64 (vw-addr symbol s) 0) 63) 4) s 0))
          0)))
    ;; The raw accessors have no unique id in the Subr header. Verify the
    ;; builtin name stored in the live object before bypassing dispatch.
    (defun nc_raw_subr_p (site)
      (let* ((symbol (nc_site_sym site))
             (fn (if (= symbol 0) 0 (ptr-read-u64 (+ symbol (vw-off symbol 24)) 0))))
        (if (and (vw-is vectorlike-only fn) (>= fn 4096)
                 (= (logand (ptr-read-u8 (vw-addr vectorlike-only fn) 0) 63) 20))
            (let* ((name (nl_eic_builtin_name (ptr-read-u64 (vw-addr vectorlike-only fn) 8))))
              (if (= name 0) 0 (= (nl_sym_sid name) (nl_sym_sid symbol))))
          0)))
    ;; Guarded direct subr call: the inline guard at the call site proved the live
    ;; function cell is the expected primitive's Subr object.  Run its directcall
    ;; entry (`nl_directcall_invoke': 0 done, 1 signalled, 2 not handled with
    ;; nothing done) on the staged words, as `nc_call' does, with the same
    ;; GNU Bcall safepoint first.  The entry re-reads the live cell's header, so
    ;; a cell changed meanwhile only costs the generic call.  2 (a declined
    ;; shape, a debug policy, a bad arity) takes the full generic call on the
    ;; SAME staged words, which owns the error and its backtrace.
    (defun nc_dsubr_call (env site stk argc resw oslot)
      (let* ((sym (nc_site_sym site))
             (fn (if (= sym 0) 0 (ptr-read-u64 (vw-addr symbol sym) 24))))
        (seq (if (< (heap-read-u64 (data-addr nl_gc_until) 0) 0) (wf_bytecode_poll) 0)
             ;; Re-read the header and check arity, debug policy and depth.
             ;; The checked leaves can use the existing rooted arguments.
             (let* ((hdr (if (vw-is vectorlike-only fn)
                             (if (< fn 4096) 0 (ptr-read-u64 (vw-addr vectorlike-only fn) 0))
                           0))
                    (desc (sar hdr 8))
                    (id (- (logand desc 255) 17))
                    (max (logand (sar desc 16) 255))
                    (valid (if (= (logand hdr 63) 20)
                               (if (>= argc (logand (sar desc 8) 255))
                                   (if (if (= max 127) 1 (<= argc max))
                                       (m5_fx_leaf_allowed env) 0) 0) 0))
                    (leaf (if (= valid 1)
                              (if (if (> argc 0) (<= argc 2) 0)
                                  (nl_directcall_leaf_value id (heap-read-u64 stk 0)
                                                            (if (= argc 2) (heap-read-u64 stk 8) (vw-nil)) env) 0)
                            0))
                    (d (cond
                        ((/= leaf 0) (seq (ptr-write-u64 resw 0 leaf) 0))
                        ((if (= valid 1) (= id 101) 0)
                         (let* ((r (nl_directcall_hash_get stk argc resw env)))
                           (if (= r 0) 0 (if (= r -3) 2 1))))
                        (t (nl_directcall_invoke fn sym stk argc env resw)))))
               (if (/= d 2) d (nc_call env site stk argc resw oslot))))))
    ;; A Subr object with no directcall entry for this call: its interpreter
    ;; descriptor's primitive (`nl_eic_prim_frame_w''s dispatch), funcall (13)
    ;; through the site, else the list apply of the legacy list it wraps.  A
    ;; wrong argument count goes to the call-out, which signals it.
    ;; subr1: with no interpreter descriptor (every builtin without a
    ;; primitive id now has a Subr object) the legacy list takes the arms it
    ;; took when it was the cell itself (`nc_builtin_call'), with no
    ;; "builtin" name test: the object proves it.
    (defun nc_desc_call (env site sym fn stk argc resw oslot)
      (let* ((p (shr (ptr-read-u64 (vw-addr vectorlike-only fn) 0) 33))
             (legacy (ptr-read-u64 (vw-addr vectorlike-only fn) 8)))
        (if (= p 0) (nc_builtin_call env site sym legacy stk argc resw oslot 1)
          (let* ((desc (logior (logand p 63) (shl (shr p 6) 8))))
            (if (= (nl_subr_arity_bad desc argc) 1) -5
              (let* ((id (nl_subr_prim desc argc))
                     (st (if (= id 13) (nc_funcall env site stk argc resw)
                           (if (if (= id 0) 1 (if (= id 14) 1 (= id 28))) -3
                             (if (<= id 12) (m5_fx_primitive_run id stk argc argc resw env (+ resw 8))
                               (if (= id 27) (m5_fx_primitive_run -14 stk argc argc resw env (+ resw 8))
                                 (nl_eic_prim2_run id stk argc resw env)))))))
                (if (= st -3) (nc_list_call env sym legacy stk argc resw oslot) st)))))))
    ;; The legacy (builtin NAME) cell FN: the call-out's kind arms on the site's
    ;; cached kind, then the list apply; -5 when FN is no builtin list.  KNOWN 1:
    ;; FN is the list a Subr object wraps, a builtin by construction.
    (defun nc_builtin_call (env site sym fn stk argc resw oslot known)
      (let* ((cache (if (= (nl_word_tag64 site) 8) site 0))
             (kind (m5_fx_site_kind cache fn argc env)))
        (if (= kind 0)
            (if (if (= known 1) 0 (= (m5_fx_builtin_name fn 0) 0)) -5
              (nc_list_call env sym fn stk argc resw oslot))
          (let* ((st (seq (ptr-write-u64 (+ resw 8) 0 fn)
                          (if (> kind 20) (m5_fx_globals_run kind stk argc argc resw env oslot)
                            (if (= kind 13) (nc_funcall env site stk argc resw)
                              ;; callpath2: `apply' on the staged words.
                              (if (= kind 14) (m5_fx_apply_run stk argc argc resw env (if (= (nl_word_tag64 site) 8) site 0))
                                (m5_fx_primitive_run kind stk argc argc resw env (+ resw 8))))))))
            (if (= st -3) (nc_list_call env sym fn stk argc resw oslot) st)))))
    ;; `funcall' with the site's callee cache (`m5_fx_callout' kind 13).
    (defun nc_funcall (env site stk argc resw)
      (m5_fx_funcall_site (if (= (nl_word_tag64 site) 8) (if (= (nl_sb_worker_p env) 1) 0 site) 0)
                          (ptr-read-u64 stk 0) stk argc (- argc 1) resw env (+ resw 8)))
    ;; The ordinary apply of the builtin FN (`m5_fx_call_list'), FN kept in the
    ;; window's definition word as the call-out keeps it.
    (defun nc_list_call (env sym fn stk argc resw oslot)
      (seq (ptr-write-u64 (+ resw 8) 0 fn)
           (m5_fx_call_list sym fn stk argc argc env resw (+ resw 16) oslot)))
    ;; nc5: GNU's frame push (bytecode.c:510-525) for an activation's window:
    ;; the WORD frame of N slots (`nl_root_frame''s layout: the header, every
    ;; slot nil) and right after it the view slot (`nl_root_reserve''s zeroed
    ;; 32-byte entry), so the view slot is MEM + the frame's padded size and
    ;; one store moves the top.  The main thread with no worker registered and
    ;; its stack set up takes it inline; anything else is
    ;; `nl_root_frame' then `nl_root_reserve' (`nc_enter_slow').  0: the
    ;; region cannot hold both (the activation answers -4, root exhausted).
    (defun nc_enter (env n)
      (let* ((top (heap-read-u64 (data-addr nl_rootstack_top) 0))
             (fb (logand (+ (* n 8) 31) -32))
             (next (+ top (+ 64 fb))))
        (if (if (= (heap-read-u64 (data-addr nl_thread_registry) 0) 0)
                (if (= top 0) 0 (<= next (+ (data-addr nl_rootstack_region) 4194304)))
              0)
            (let* ((slot (+ top 32)) (end (+ slot (* n 8))) (view (+ slot fb)))
              (seq
               (ptr-write-u64 top 0 1464226381)
               (ptr-write-u64 top 8 n)
               (ptr-write-u64 top 16 0)
               (ptr-write-u64 top 24 0)
               (while (< slot end)
                 (seq (ptr-write-u64 slot 0 (vw-nil))
                      (setq slot (+ slot 8))))
               (ptr-write-u64 view 0 0)
               (ptr-write-u64 view 8 0)
               (ptr-write-u64 view 16 0)
               (ptr-write-u64 view 24 0)
               (ptr-write-u64 (data-addr nl_rootstack_top) 0 next)
               (+ top 32)))
          (nc_enter_slow env n fb))))
    ;; A worker, an uninitialised stack or a full region: the general frame
    ;; and slot; a view slot not adjacent to the frame (the region's scratch
    ;; fallback) is refused, so the caller's MEM + FB is always the slot.
    (defun nc_enter_slow (env n fb)
      (let* ((mark (nl_root_mark env)) (mem (nl_root_frame env n)))
        (if (= mem 0) 0
          (if (= (nl_root_reserve env) (+ mem fb)) mem
            (seq (nl_root_release env mark) 0)))))
    ;; The same with 0-3 arguments staged here (window MEM, 0: not reserved).
    (defun nc_call0 (env site mem oslot)
      (if (= mem 0) -4 (nc_call env site (+ mem 24) 0 mem oslot)))
    (defun nc_call1 (env site mem oslot a)
      (if (= mem 0) -4
        (seq (ptr-write-u64 (+ mem 24) 0 a)
             (nc_call env site (+ mem 24) 1 mem oslot))))
    (defun nc_call2 (env site mem oslot a b)
      (if (= mem 0) -4
        (seq (ptr-write-u64 (+ mem 24) 0 a) (ptr-write-u64 (+ mem 32) 0 b)
             (nc_call env site (+ mem 24) 2 mem oslot))))
    (defun nc_call3 (env site mem oslot a b c)
      (if (= mem 0) -4
        (seq (ptr-write-u64 (+ mem 24) 0 a) (ptr-write-u64 (+ mem 32) 0 b)
             (ptr-write-u64 (+ mem 40) 0 c)
             (nc_call env site (+ mem 24) 3 mem oslot))))
    ;; A fixnum op whose fast path failed: OPN = opcode + 256 * argument
    ;; count.  The generic arm of `m5_fx_run_body' (bignum-range words),
    ;; else the canonical intrinsic provider, independent of SITE's cell.
    (defun nc_arith (env site mem oslot opn a b)
      (if (= mem 0) -4
        (let* ((op (logand opn 255))
               (r (if (> opn 511) (nc_arith_slow op a b) (nc_incdec_slow op a))))
          (if (/= r -1) (seq (ptr-write-u64 mem 0 r) 0)
            (let* ((argc (if (> opn 511) 2 1)))
              (seq (ptr-write-u64 (+ mem 24) 0 a)
                   (if (= argc 2) (ptr-write-u64 (+ mem 32) 0 b) 0)
                   (m5_fx_intrinsic_slow op env site (+ mem 24) argc argc mem (+ mem 8) oslot)))))))
    ;; The words of the first N elements of the argument list ARGS into DST
    ;; (`m5_fx_run_body''s list copy; the window's other words stay nil).
    (defun nc_list_words (args dst n)
      (let* ((i 0) (a args))
        (seq (while (< i n)
               (seq (ptr-write-u64 (+ dst (* i 8)) 0 (heap-read-u64 (nl_word_payload a) 0))
                    (setq a (heap-read-u64 (nl_word_payload a) 8))
                    (setq i (+ i 1))))
             dst)))
    (defun nc_nthcdr (args n)
      (let* ((i 0) (a args))
        (seq (while (< i n)
               (seq (setq a (heap-read-u64 (nl_word_payload a) 8)) (setq i (+ i 1))))
             a)))
    ;; Baref fast path: a record or plain vector object and an in-range fixnum
    ;; index; 0 (never a WORD) leaves the case to the generic call.
    (defun nc_aref_fast (arr index)
      (if (vw-is string arr)
          (if (< arr 4096) 0
            (if (vw-is fixnum index)
                (let* ((hdr (vw-addr string arr)) (i (vw-fixnum-sar index)))
                  (if (< i 0) 0
                    (if (< (ptr-read-u64 hdr 8) 0)
                        (if (>= i (logand (ptr-read-u64 hdr 0) 9223372036854775807)) 0
                          (let* ((data (ptr-read-u64 hdr 24)))
                            (if (< data 4096) 0
                              (vw-fixnum (ptr-read-u8 data i)))))
                      ;; In a multibyte string with no continuation bytes the
                      ;; character and byte indexes coincide.  A non-ASCII byte
                      ;; still needs the general decoder.
                      (let* ((chars (logand (ptr-read-u64 hdr 0) 9223372036854775807)))
                        (if (and (= chars (ptr-read-u64 hdr 8)) (< i chars))
                            (let* ((data (ptr-read-u64 hdr 24)))
                              (if (< data 4096) 0
                                (let* ((byte (ptr-read-u8 data i)))
                                  (if (< byte 128) (vw-fixnum byte) 0))))
                          0)))))
              0))
      (if (vw-is vectorlike-only arr)
          (if (< arr 4096) 0
            (if (vw-is fixnum index)
                (let* ((hdr (ptr-read-u64 (vw-addr vectorlike-only arr) 0)) (k (logand hdr 63)) (i (vw-fixnum-sar index)))
                  (if (= k 12)
                      (if (if (< i 1) 1 (> i (sar hdr 8))) 0
                        (heap-read-u64 (vw-addr vectorlike-only arr) (+ 16 (* (- i 1) 8))))
                    (if (= k 8)
                        (if (= (bf_nemacs_char_table_owned_vector_p arr) 1) 0
                          (if (= (sar hdr 8) 7) 0
                            (if (if (< i 0) 1 (>= i (sar hdr 8))) 0
                              (heap-read-u64 (vw-addr vectorlike-only arr) (+ 8 (* i 8))))))
                      0)))
              0))
        ;; Genuine BoolVector is a legacy tag-10 slot, not a vectorlike
        ;; header: its payload box owns N bits and low-bit-first bytes.
        (if (vw-is view arr)
            (if (< arr 4096) 0
              (if (vw-is fixnum index)
                  (if (= (ptr-read-u8 arr 0) 10)
                      (let* ((box (ptr-read-u64 arr 8)) (i (vw-fixnum-sar index)))
                        (if (if (< box 4096) 1 (vw-isnt view box)) 0
                          (if (if (< i 0) 1 (>= i (ptr-read-u64 box 0))) 0
                            (let* ((data (ptr-read-u64 box 8)))
                              (if (< data 4096) 0
                                (if (= (logand (sar (ptr-read-u8 data (sar i 3))
                                                   (logand i 7)) 1) 0)
                                    (vw-nil) (vw-t)))))))
                    0)
                0))
          0))))
    ;; Baset fast path on a record slot K > 0 or a plain vector element, as
    ;; `wf_bytecode_vector_primitive' installs it; 0 for the generic call.
    (defun nc_aset_fast (arr index value)
      (if (vw-is vectorlike-only arr)
          (if (< arr 4096) 0
            (if (vw-is fixnum index)
                (let* ((hdr (ptr-read-u64 (vw-addr vectorlike-only arr) 0)) (k (logand hdr 63)) (i (vw-fixnum-sar index)))
                  (if (= k 12)
                      (if (if (< i 1) 1 (> i (sar hdr 8))) 0
                        (seq (atomic-fetch-add 268435544 1)
                             (ptr-write-u64 (+ (vw-addr vectorlike-only arr) (+ 16 (* (- i 1) 8))) 0
                                            (if (vw-is fixnum value) value (nl_word_canon value)))
                             value))
                    (if (= k 8)
                        (if (= (bf_nemacs_char_table_owned_vector_p arr) 1) 0
                          (if (= (sar hdr 8) 7) 0
                            (if (if (< i 0) 1 (>= i (sar hdr 8))) 0
                              (seq (if (= (logand hdr 192) 192)
                                       (wf_dirty) (atomic-fetch-add 268435544 1))
                                   (ptr-write-u64 (+ (vw-addr vectorlike-only arr) (+ 8 (* i 8))) 0 value)
                                   value))))
                      0)))
              0))
        0))
    ;; nc3: out-of-line parts of GNU's opcode primitives (see
    ;; `nelisp-cc-fxir-native--inline-fast').  Each answers the result word,
    ;; or 0 (never a WORD) for the generic call, which owns every error.
    ;; The header-kind tests of `wf_bytecode_predicate' on an object word A
    ;; (class 110): OP is GNU's opcode, 57 symbolp, 58 consp, 59 stringp,
    ;; 60 listp, 167 numberp, 168 integerp.  A positioned symbol (kind 19,
    ;; flag-dependent) goes out.
    (defun nc_pred6 (op a)
      (if (< a 4096) 0
        (let* ((k (logand (ptr-read-u64 (vw-addr vectorlike a) 0) 63)))
          (if (= op 59) (if (if (= k 5) 1 (if (= k 6) 1 (if (= k 14) 1 (= k 15)))) (vw-t) (vw-nil))
            (if (= op 168) (if (if (= k 2) 1 (= k 13)) (vw-t) (vw-nil))
              (if (= op 167) (if (if (= k 2) 1 (if (= k 3) 1 (= k 13))) (vw-t) (vw-nil))
                (if (= op 60) (if (if (= k 0) 1 (= k 7)) (vw-t) (vw-nil))
                  (if (= op 58) (if (= k 7) (vw-t) (vw-nil))
                    (if (= k 19) 0
                      (if (if (= k 4) 1 (if (= k 16) 1 (if (= k 0) 1 (= k 1)))) (vw-t) (vw-nil)))))))))))
    ;; `fboundp' of an interned or other kind-4 symbol object, read from its
    ;; function cell (+24) as `bf_function_cell_w' does: 7, 3, or 0 to take the
    ;; generic call.  Words 0, 2, 3 and the unbound marker are nil.  A legacy
    ;; view (low bits 0) or a kind-0 object may itself be nil and declines.
    (defun nc_fboundp_fast (env sym)
      (if (vw-is symbol sym)
          (if (< sym 4096) 0
            (if (= (logand (ptr-read-u8 (vw-addr symbol sym) 0) 63) 4)
                (let* ((w (ptr-read-u64 (vw-addr symbol sym) 24)))
                  (if (= w 0) (vw-nil)
                    (if (= w 2) (vw-nil)
                      (if (vw-is nil w) (vw-nil)
                        (if (vw-is view w) 0
                          (if (vw-is vectorlike w)
                              (let* ((k (logand (ptr-read-u8 (vw-addr vectorlike w) 0) 63)))
                                (if (= k 0) 0
                                  (if (= k 16)
                                      (if (= (wf_bytecode_w_unbound_p env w) 1) (vw-nil) (vw-t))
                                    (vw-t))))
                            (vw-t)))))))
              0))
        0))
    ;; `boundp' of a plain symbol: the test of the variable read
    ;; (`nl_gv_fast_s': kind 4 with redirect 0, no worker, no root-pin
    ;; capture), so aliases, buffer-local, forwarded and thread values decline.
    ;; An unbound keyword is left to the primitive.
    (defun nc_boundp_fast (env sym)
      (if (vw-is symbol sym)
          (if (< sym 4096) 0
            (if (= (logand (ptr-read-u64 (vw-addr symbol sym) 0) 831) 4)
                (if (= (logior (ptr-read-u64 env 168)
                               (ptr-read-u64 (data-addr nl_thread_registry) 0))
                       0)
                    (if (/= (ptr-read-u64 (data-addr nl_root_pin_control) 48) 2)
                        (let* ((v (ptr-read-u64 (vw-addr symbol sym) 16)))
                          (if (vw-is immediate v) (vw-t)
                            (if (= (wf_bytecode_w_unbound_p env v) 1)
                                (if (= (bf_keyword_raw sym) 1) 0 (vw-nil))
                              (vw-t))))
                      0)
                  0)
              0))
        0))
    ;; Bmult on two fixnum words: operands inside 32 bits (`nl_eic_prim_arith'
    ;; id 17), a product inside the fixnum range.
    (defun nc_mul_fast (a b)
      (let* ((x (vw-fixnum-sar a)) (y (vw-fixnum-sar b)))
        (if (if (= (sar (shl x 33) 33) x) (= (sar (shl y 33) 33) y) 0)
            (let* ((p (* x y)))
              (if (= (vw-fixnum-sar (vw-fixnum-scale-shl p)) p) (vw-fixnum-shl p) 0))
          0)))
    ;; Brem on two fixnum words, divisor not 0: GNU's truncating remainder
    ;; (`m5_fx_primitive_run' -17).
    (defun nc_rem_fast (a b)
      (let* ((x (vw-fixnum-sar a)) (y (vw-fixnum-sar b)))
        (vw-fixnum-shl (- x (* (/ x y) y)))))
    ;; Bequal: `wf_eqd', the public equal's decision (`bf_equal_dispatch_w');
    ;; 2 (records, char-tables, positioned symbols, cycles, deep nesting) goes
    ;; to the generic call, which runs the Lisp reference.
    (defun nc_equal_fast (a b)
      (let* ((r (wf_eqd a b 0)))
        (if (= r 1) (vw-t) (if (= r 0) (vw-nil) 0))))
    ;; Bmemq over direct conses with the VM's word `eq'; an improper or legacy
    ;; tail, or more than 65536 elements, goes to the generic call.
    (defun nc_memq_fast (x l)
      (let* ((cur l) (res 0) (n 0))
        (seq
         (while (if (= res 0) (vw-is cons cur) 0)
           (let* ((e (ptr-read-u64 (vw-addr cons cur) 0)))
             (if (if (= e x) 1 (if (vw-both-immediate e x) 0 (wf_bytecode_w_eqw e x)))
                 (setq res cur)
               (seq (setq cur (ptr-read-u64 (vw-addr cons cur) 8))
                    (setq n (+ n 1))
                    (if (> n 65536) (setq res 1) 0)))))
         (if (= res 1) 0 (if (/= res 0) res (if (vw-is nil cur) (vw-nil) 0))))))
    (defun nc_assq_fast (key list)
      (wf_bytecode_w_assq_fast key list))
    ;; Bnthcdr (MODE 1) / Bnth (MODE 0): a fixnum count 0..65536 over direct
    ;; conses; a tail that is neither a cons nor nil before the count is used
    ;; up (the wrong-type error) goes out.
    (defun nc_nthcdr_fast (nw l mode)
      (if (vw-is fixnum nw)
          (let* ((i (vw-fixnum-sar nw)) (cur l))
            (if (if (< i 0) 1 (> i 65536)) 0
              (seq
               (while (if (> i 0) (vw-is cons cur) 0)
                 (seq (setq cur (ptr-read-u64 (vw-addr cons cur) 8)) (setq i (- i 1))))
               (if (vw-is nil cur) (vw-nil)
                 (if (> i 0) 0
                   (if (= mode 1) cur
                     (if (vw-is cons cur) (ptr-read-u64 (vw-addr cons cur) 0) 0)))))))
        0))
    ;; A genuine legacy bool vector stores its bit count in its payload.
    ;; Other unusual sequence representations take the generic call.
    (defun nc_bool_length (value)
      (if (and (vw-is view value) (>= value 4096)
               (= (ptr-read-u8 value 0) 10))
          (let* ((box (ptr-read-u64 value 8)))
            (if (and (>= box 4096) (vw-is view box))
                (let* ((n (ptr-read-u64 box 0)))
                  (if (and (>= n 0) (< n ,(nelisp-value-width-constant lp64 :fixnum-limit)))
                      (vw-fixnum-shl n) 0))
              0))
        0))
    ;; Bset (KIND 22) / Bsymbol_value (21): the VM's globals arm on A (and B)
    ;; staged in the window; a case it declines takes the generic call.
    (defun nc_globals (env site mem oslot kind a b)
      (if (= mem 0) -4
        (let* ((argc (if (= kind 22) 2 1)))
          (seq (ptr-write-u64 (+ mem 24) 0 a)
               (if (= kind 22) (ptr-write-u64 (+ mem 32) 0 b) 0)
               (let* ((st (m5_fx_globals_run kind (+ mem 24) argc argc mem env oslot)))
                 (if (= st -3) (nc_call env site (+ mem 24) argc mem oslot) st))))))
    (defun nc_arith_slow (op a b)
      ;; The generic arm of `m5_fx_run_body' for operands that are not both
      ;; immediate fixnums (bignum-range words, overflow): -1 asks for a call-out.
      (if (= (+ (m5_fx_int_p a) (m5_fx_int_p b)) 2)
          (if (= op 6) (if (< (wf_bytecode_w_int a) (wf_bytecode_w_int b)) (vw-t) (vw-nil))
            (if (= op 13) (if (= (wf_bytecode_w_int a) (wf_bytecode_w_int b)) (vw-t) (vw-nil))
              (if (= op 14) (if (> (wf_bytecode_w_int a) (wf_bytecode_w_int b)) (vw-t) (vw-nil))
                (m5_fx_fix (if (= op 4) (+ (wf_bytecode_w_int a) (wf_bytecode_w_int b))
                             (- (wf_bytecode_w_int a) (wf_bytecode_w_int b)))))))
        ;; gnu562: a float operand computes in place (`m5_fx_float_arith').
        (m5_fx_float_arith op a b)))
    (defun nc_incdec_slow (op a)
      (if (= (m5_fx_int_p a) 1)
          (m5_fx_fix (if (= op 7) (+ (wf_bytecode_w_int a) 1) (- (wf_bytecode_w_int a) 1)))
        (m5_fx_float_incdec op a))))
  "Shared out-of-line helpers (inline boundaries, so bodies stay small).")

(defconst nelisp-cc-fxir-native--fixed-boundaries
  '(nc_truthy_slow nc_call nc_make_closure nc_call0 nc_call1 nc_call2 nc_call3 nc_arith nc_list_words nc_nthcdr
    nc_aref_fast nc_aset_fast nc_arith_slow nc_incdec_slow nc_run
    nc_boxed_subr_call nc_dsubr_call nc_readonly_leaf_ok
    ;; nc5
    nc_enter nc_enter_slow nc_direct_exit nc_direct_depth_status
    ;; nc3
    nc_desc_call nc_builtin_call nc_funcall nc_list_call nc_pred6 nc_mul_fast nc_rem_fast
    nc_equal_fast nc_memq_fast nc_assq_fast nc_nthcdr_fast nc_bool_length nc_globals
    nc_fboundp_fast nc_boundp_fast
    ;; nc4
    nc_catch_push nc_catch_pop nc_catch_match nc_cc_match nc_unbind_n nc_unbind_to nc_exit_put nc_entry_check
    nc_late_varref nc_late_varset nc_late_special_p nc_late_varbind)
  "Shared helpers the unit inliner must leave as calls.")

(defun nelisp-cc-fxir-native--profile-variable-p (variable name)
  (and (symbolp variable)
       (or (eq variable name)
           (string-suffix-p (concat "_" (symbol-name name)) (symbol-name variable)))))

(defun nelisp-cc-fxir-native--profile-activations (form)
  "Add recorder hooks after FORM has passed the native row proofs.
Recognize the direct wrapper's exact frame transitions, including when the
inline compiler gave its local variables hygienic names."
  (if (atom form) form
    (let ((out (mapcar #'nelisp-cc-fxir-native--profile-activations form)))
      (if (not (eq (car out) 'seq)) out
        (pcase (last out 2)
          (`((ptr-write-u64 ,state 0 (+ ,depth 1)) ,frame)
           (if (and (nelisp-cc-fxir-native--profile-variable-p state 'bstate)
                    (nelisp-cc-fxir-native--profile-variable-p depth 'bdepth)
                    (nelisp-cc-fxir-native--profile-variable-p frame 'bfr))
               (append (butlast out)
                       `((if (= (ptr-read-u64 (data-addr nl_prof_state) 8) env)
                             (nl_prof_enter env ,frame 3) 0)
                         ,frame))
             out))
          (`((ptr-write-u64 ,state 0 (- (ptr-read-u64 ,source 0) 1)) 0)
           (if (and (eq state source)
                    (nelisp-cc-fxir-native--profile-variable-p state 'fstate))
               (append (butlast out 2)
                       `((if (= (ptr-read-u64 (data-addr nl_prof_state) 8) env)
                             (nl_prof_leave env ,state) 0))
                       (last out 2))
             out))
          (_ out))))))

(defun nelisp-cc-fxir-native-source ()
  "AOT source `(seq (defun ...) ...)' for every row."
  (let* ((rows (nelisp-cc-fxir-native-all-rows))
         (ids (sort (mapcar #'cadr rows) #'<)))
    (if (null rows)
        '(seq (defun nc_run (id code env out args nparams argw wout) -3))
      (let* ((nelisp-cc-fxir-native--row-index (make-hash-table :test 'eq))
             (nelisp-cc-fxir-native--direct-ids nil)
             (load-data (rassq 'nelisp-fxir-native-load-data
                               nelisp-cc-fxir-native--data-files))
             (load-names (and load-data
                              (mapcar #'car (nelisp-cc-fxir-native--read-data
                                             (car load-data) (cdr load-data))))))
        (dolist (r rows)
          (unless (nth 6 r) (puthash (car r) r nelisp-cc-fxir-native--row-index)))
        (let ((defuns (mapcar (lambda (row)
                                (let ((nelisp-cc-fxir-native--mutant (eq (nth 6 row) :mutant))
                                      (nelisp-cc-fxir-native--live-calls
                                       (memq (car row) load-names)))
                                  (nelisp-cc-fxir-native--defun row)))
                              rows)))
          (setq nelisp-cc-fxir-native--wrapper-names
                (mapcar (lambda (id) (intern (format "nc_d_%d" id)))
                        (sort (copy-sequence nelisp-cc-fxir-native--direct-ids) #'<)))
          `(seq
            ,@nelisp-cc-fxir-native--shared-source
            ,@(mapcar #'nelisp-cc-fxir-native--profile-activations defuns)
            ;; The direct entries the rows call (nativecomp N2).
            ,@(mapcar (lambda (id)
                        (nelisp-cc-fxir-native--profile-activations
                         (nelisp-cc-fxir-native--wrapper
                          (cl-find-if (lambda (r) (and (= (nth 1 r) id) (not (nth 6 r)))) rows))))
                      (sort (copy-sequence nelisp-cc-fxir-native--direct-ids) #'<))
            (defun nc_resolve (id)
              ,(nelisp-cc-fxir-native--dispatch ids 0 (1- (length ids))))
            (defun nc_cached_entry (id)
              (if (if (< id 0) 1 (>= id 8192)) (nc_resolve id)
                (let* ((slot (+ (data-addr nl_nc_entry_cache) (* id 8)))
                       (entry (ptr-read-u64 slot 0)))
                  (if (/= entry 0) entry
                    (let* ((resolved (nc_resolve id)))
                      (seq (ptr-write-u64 slot 0 resolved) resolved))))))
            (defun nc_run (id code env out args nparams argw wout)
              (let* ((entry (nc_cached_entry id)))
                (if (= entry 0) -3
                  (seq (if (= (ptr-read-u64 (data-addr nl_prof_state) 8) env)
                           (nl_prof_tier env 3) 0)
                       (call-ptr entry code env out args nparams argw wout)))))))))))

(defun nelisp-cc-fxir-native-preparation-source ()
  "Generate a separate unit whose rows accept rooted argument and result WORDs."
  (let ((nelisp-cc-fxir-native--word-only t))
    (append (nelisp-cc-fxir-native-source)
            '((defun nc_run_words_v3 (id code env nparams argw wout)
                (if (or (< nparams 0) (> nparams 65535)
                        (= wout 0) (and (> nparams 0) (= argw 0)))
                    -3
                  ;; OUT=0 leaves the existing row entry proof enabled.
                  (nc_run id code env 0 0 nparams argw wout)))))))

(defun nelisp-cc-fxir-native-partition-source (source direct)
  "Partition SOURCE at its existing non-inlined direct-entry boundary.
DIRECT selects nc_d_ID wrappers; the other unit retains rows and shared
helpers. The direct unit imports those same helpers for ordinary inlining.
A target without baked rows has no wrappers; its direct unit holds one unused
function, because the compiler rejects an empty unit."
  (let ((forms (cl-remove-if-not
                (lambda (form)
                  (eq (not (null (and (eq (car-safe form) 'defun)
                                      (string-match-p "\\`nc_d_[0-9]+\\'"
                                                      (symbol-name (cadr form))))))
                      (and direct t)))
                (cdr source))))
    (cons 'seq (or forms '((defun nc_direct_unit_empty () 0))))))

(defconst nelisp-cc-fxir-native--source (nelisp-cc-fxir-native-source)
  "WORD-ABI AOT lowering of the harvested prelude closures (its own unit).")

(defun nelisp-cc-fxir-native--closed-scalar-helpers (&optional forms target)
  "Return unique closed scalar providers in FORMS for supported TARGET.
This deliberately small effect summary proves only absence of calls, memory,
global references and traps.  Ordinary inlining still applies all its checks.
The source DSL is inspected before normalization: every accepted operation
already has a nontrapping scalar compiler lowering.  Unknown syntax declines."
  (when (member (or target (getenv "NELISP_STANDALONE_TARGET") "linux-x86_64")
                '("linux-x86_64" "linux-aarch64" "linux-arm64"))
    (let ((providers (make-hash-table :test 'eq)) result
          (catalog (nelisp-value-layout-lower
                    (or forms nelisp-cc-fxir-native--shared-source))))
      (cl-labels
          ((binder-p (name)
             (and (symbolp name) name (not (memq name '(t nil)))
                  (not (keywordp name))
                  (not (string-prefix-p "&" (symbol-name name)))
                  (not (special-variable-p name))))
           (walk (expr scope)
             (cond
              ((integerp expr) (<= (- (expt 2 63)) expr (1- (expt 2 63))))
              ((symbolp expr) (and (memq expr scope) t))
              ((not (proper-list-p expr)) nil)
              ((eq (car expr) 'let*)
               (and (= (length expr) 3) (proper-list-p (cadr expr))
                    (let ((locals scope) (ok t))
                      (dolist (binding (cadr expr))
                        (if (and (proper-list-p binding) (= (length binding) 2)
                                 (binder-p (car binding))
                                 (not (memq (car binding) locals))
                                 (walk (cadr binding) locals))
                            (push (car binding) locals)
                          (setq ok nil)))
                      (and ok (walk (caddr expr) locals)))))
              ((eq (car expr) 'if)
               (and (= (length expr) 4)
                    (cl-every (lambda (x) (walk x scope)) (cdr expr))))
              ((and (memq (car expr) '(+ - * logand logior logxor shl sar = /= < <= > >=))
                    (= (length expr) 3) (not (memq (car expr) scope)))
               (and (walk (cadr expr) scope) (walk (caddr expr) scope)))
              (t nil))))
        (when (and (proper-list-p catalog)
                   (cl-every
                    (lambda (form)
                      (and (proper-list-p form) (= (length form) 4)
                           (eq (car form) 'defun) (binder-p (cadr form))
                           (not (gethash (cadr form) providers))
                           (proper-list-p (nth 2 form))
                           (cl-every #'binder-p (nth 2 form))
                           (= (length (nth 2 form))
                              (length (delete-dups (copy-sequence (nth 2 form)))))
                           (progn (puthash (cadr form) (list form) providers) t)))
                    catalog))
        (maphash
         (lambda (name definitions)
           (when (= (length definitions) 1)
             (let* ((form (car definitions)) (args (nth 2 form)))
               (when (and (= (length form) 4) (proper-list-p args)
                          (cl-every #'binder-p args)
                          (= (length args) (length (delete-dups (copy-sequence args))))
                          (walk (nth 3 form) args))
                 (push name result)))))
         providers)))
      (nreverse result))))

(defconst nelisp-cc-fxir-native--boundaries
  (append nelisp-cc-fxir-native--fixed-boundaries
          nelisp-cc-fxir-native--wrapper-names)
  "Names the unit inliner must leave as calls: the shared helpers and the
direct-call wrappers (inlined, each would copy its callee's entry into every
caller).")

(defconst nelisp-cc-fxir-native--install-tokens
  ["(:late-ref " "(:call " "(:const " "(:slot " "(:late-bind " "(:inline "
   "(:late-set " "(:seq " "(:varref " "(:store " "(:let " "(:and "
   "(:setslot " "(:while " "(:varbind " "(:unwind-protect "
   ") (:const " ") (:call " ") (:late-ref " ") (:slot "
   "(:if " "(:or " "))))" ")))" "(:slot 0)" "(:slot 1)" "(:slot 2)"]
  "Common prefixes in the printed installation records.")

(defun nelisp-cc-fxir-native--install-row-text (row)
  "Serialize ROW, abbreviating common IR prefixes in large records."
  (let* ((print-length nil)
         (print-level nil)
         (case-fold-search nil)
         (text (prin1-to-string (list (nth 3 row) (nth 4 row) (nth 5 row)))))
    ;; Medium and large records provide most of the binary savings.  Keep short rows
    ;; directly readable because deferred registration may read them on a
    ;; function's first use.  A tilde introduces an abbreviation only in
    ;; packed records.
    (if (or (< (length text) 128) (string-search "~" text))
        text
      (let* ((tokens nelisp-cc-fxir-native--install-tokens)
             (packed
              (replace-regexp-in-string
               (regexp-opt (append tokens nil))
               (lambda (token) (string ?~ (+ ?a (cl-position token tokens :test #'equal))))
               text t t)))
        (concat "~" packed)))))

(defun nelisp-cc-fxir-native-install-table-source ()
  "Source text of the native install table and its abbreviation dictionary.
Each row is (NAME ID TEXT [:mutant]).  TEXT stores (CALLEES IR ARITY)
as a string to keep the install data off the collector's cons walk."
  (let ((print-length nil) (print-level nil) (print-circle t) (print-gensym t)
        (print-escape-multibyte t) (print-escape-nonascii t))
    (format "(defconst nelisp-nc--install-tokens %S)\n(defconst nelisp-nc--table '%S)\n"
            nelisp-cc-fxir-native--install-tokens
            (mapcar (lambda (r)
                      (append (list (nth 0 r) (nth 1 r)
                                    (nelisp-cc-fxir-native--install-row-text r))
                              (and (nth 6 r) (list (nth 6 r)))))
                    (nelisp-cc-fxir-native-all-rows)))))

;; Stage 1 (doc 231): static call-cost census.  Diagnostic only; nothing on
;; the lowering path calls it.
(defun nelisp-cc-fxir-native-call-census (lowered)
  "Return a plist of static cost components of LOWERED, a (STMTS . VALUE) pair.
STMTS is the top-level statement list of the lowering; keys:
 :stmts      number of top-level statements.
 :fallible   top-level statements whose FALLIBLE flag is non-nil.
 :call-outs  forms, at any depth, whose head is a generic dispatch entry:
             `nc_call', `nc_call0'..`nc_call3' (generic call), `nc_globals'
             (Bset / Bsymbol_value arm) or `nc_d_<ID>' (guarded direct call).
 :guards     `if' forms, at any depth, whose test is not the status check
             `(= st 0)' (fast-path tag tests, the fast-path-declined test
             `(= tN 0)', truthiness tests).
 :temps      distinct temporaries `t<digits>' appearing in STMTS or VALUE.
 :forms-size cons cells of the statement forms (the FORM half of each
             statement, not the flag wrapper) plus the VALUE."
  (let ((stmts (car lowered)) (value (cdr lowered))
        (outs 0) (guards 0) (temps nil) (size 0))
    (cl-labels ((walk (x)
                  (cond
                   ((consp x)
                    (cl-incf size)
                    (when (symbolp (car x))
                      (let ((h (symbol-name (car x))))
                        (when (or (string-match-p "\\`nc_call[0-9]*\\'" h)
                                  (string-match-p "\\`nc_d_[0-9]+\\'" h)
                                  (equal h "nc_dsubr_call")
                                  (equal h "nc_globals"))
                          (cl-incf outs)))
                      (when (and (eq (car x) 'if) (not (equal (cadr x) '(= st 0))))
                        (cl-incf guards)))
                    (walk (car x))
                    (walk (cdr x)))
                   ((and x (symbolp x) (string-match-p "\\`t[0-9]+\\'" (symbol-name x)))
                    (cl-pushnew x temps)))))
      (dolist (s stmts) (walk (cdr s)))
      (walk value))
    (list :stmts (length stmts)
          :fallible (cl-count-if #'car stmts)
          :call-outs outs :guards guards
          :temps (length temps) :forms-size size)))

(provide 'nelisp-cc-fxir-native)
;;; nelisp-cc-fxir-native.el ends here
