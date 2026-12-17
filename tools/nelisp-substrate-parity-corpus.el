;;; nelisp-substrate-parity-corpus.el --- shared probe corpus for the substrate-parity gate  -*- lexical-binding: t; -*-

;;; Commentary:

;; Pure data, read by `tools/nelisp-substrate-parity.el' and never evaluated
;; directly by this file.  Each entry is (INDEX TAG FORM):
;;
;;   INDEX  a stable integer identity for the entry.  Ledger keys and
;;          findings name a form by this number, so once assigned an
;;          index is never reused for a different form -- add new entries
;;          at the end, at the next unused index, rather than renumbering.
;;   TAG    `shared' -- also run against host Emacs and compared to it;
;;          `standalone-only' -- run only across the NeLisp substrates,
;;          because the form probes a NeLisp-internal name or a behavior
;;          host Emacs has no reason to share.
;;   FORM   an Elisp form.  Every form here evaluates to 0 or 1 (never a
;;          raw value): the point of this corpus is cross-substrate
;;          identity checking, not measuring an interesting number, and a
;;          normalized boolean is exactly comparable everywhere a printer
;;          exists and exactly encodable in a process exit status where
;;          one does not (see the driver's bare-substrate fallback).
;;          Nondeterministic primitives (`emacs-pid', `random',
;;          `make-temp-name') are wrapped in a property check, never
;;          compared by raw value -- this is the exact shape of the
;;          regression this gate exists for: a primitive probed in one
;;          substrate and generalized to another.

(defconst nelisp-substrate-parity-corpus
  '(
    ;; -- intern / intern-soft / read-from-string canonicality for "nil"
    ;; and "t" (fixed 2026-08-19 at the native level, commit 342d098cc;
    ;; these pin that the fix holds across every entry point, not just
    ;; the one it was measured through).
    (0  shared (if (eq (intern "nil") nil) 1 0))
    (1  shared (if (eq (intern "t") t) 1 0))
    (2  shared (if (eq (intern-soft "nil") nil) 1 0))
    (3  shared (if (eq (intern-soft "t") t) 1 0))
    (4  shared (if (eq (car (read-from-string "nil")) nil) 1 0))
    (5  shared (if (eq (car (read-from-string "t")) t) 1 0))
    ;; An uninterned symbol named "nil" is a different object from the
    ;; canonical `nil'; `eq' must say so.
    (6  shared (if (eq (make-symbol "nil") nil) 0 1))

    ;; -- length vs string-bytes / aref on a string with a raw byte >= 128.
    ;; Built with `unibyte-string' rather than a literal non-ASCII source
    ;; character, so the corpus file itself stays plain ASCII and this
    ;; probes string representation, not source-file decoding.
    (7  shared (let ((s (unibyte-string 233)))
                 (if (= (length s) (string-bytes s)) 1 0)))
    (8  shared (let ((s (unibyte-string 233)))
                 (if (= (aref s 0) 233) 1 0)))

    ;; -- mod/% sign conventions and floor/truncate pairs.
    (9  shared (if (= (mod 7 -3) -2) 1 0))
    (10 shared (if (= (% 7 -3) 1) 1 0))
    (11 shared (if (= (mod -7 3) 2) 1 0))
    (12 shared (if (= (% -7 3) -1) 1 0))
    (13 shared (if (and (= (floor 7 2) 3) (= (truncate 7 2) 3)) 1 0))
    (14 shared (if (and (= (floor -7 2) -4) (= (truncate -7 2) -3)) 1 0))

    ;; -- match-data survival across an intervening `string-match-p' call.
    ;; Fixed 2026-08-22: `string-match-p' used to share `string-match''s
    ;; body and clobber match-data, unlike host Emacs's documented
    ;; contract that `-p' leaves it untouched.  This form pins the real
    ;; correctness contract now -- md1 and md2 must be `equal' on every
    ;; substrate, matching host Emacs, not merely agreeing with each
    ;; other on a shared wrong answer.
    (15 shared (let (md1 md2)
                 (string-match "b" "abc")
                 (setq md1 (match-data))
                 (string-match-p "x" "xyz")
                 (setq md2 (match-data))
                 (if (equal md1 md2) 1 0)))

    ;; -- condition-case's error/t handler must not eat a throw meant for
    ;; an enclosing catch (fixed 2026-08-19; see
    ;; feedback_nelisp_condition_case_eats_throw).
    (16 shared (if (equal (catch 'parity-tag
                            (condition-case nil
                                (throw 'parity-tag 'ok)
                              (error 'caught-wrongly)))
                          'ok)
                   1 0))

    ;; -- equal/eq on shared quoted literals.  17 is unrelated conses
    ;; (equal, not eq).  18 is the real trap: a lambda closing over one
    ;; quoted literal, called twice, where the first call's destructive
    ;; `nreverse' corrupts what the second call sees (see
    ;; feedback_elisp_quoted_literal_nreverse_share).  On host Emacs the
    ;; second call does NOT reproduce "(3 2 1)" -- it sees the mutated
    ;; remnant of the first call's `nreverse' -- so this pins CURRENT
    ;; (surprising) behavior rather than asserting a "correct" one; the
    ;; value that matters is that every substrate lands on the same side.
    (17 shared (if (equal '(1 2 3) (list 1 2 3)) 1 0))
    (18 shared (if (equal (let ((f (lambda () (nreverse '(1 2 3)))))
                            (list (funcall f) (funcall f)))
                          (list '(3 2 1) '(3 2 1)))
                   1 0))

    ;; -- format %S print-depth behavior on a deep acyclic structure.
    ;; Built by a loop rather than a literal nested quote so the depth is
    ;; not hostage to hand-counted parens; checked by round-tripping
    ;; through `read' and by the absence of a truncation marker, which
    ;; catches an early print-level cutoff without needing the exact
    ;; printed string spelled out here.
    (19 shared (let ((data nil) (i 8))
                 (while (> i 0)
                   (setq data (list i data))
                   (setq i (1- i)))
                 (if (and (equal (read (format "%S" data)) data)
                         (not (string-match "\\.\\.\\." (format "%S" data))))
                     1 0)))

    ;; -- the WHY: emacs-pid / random probed in one substrate and
    ;; generalized to another was this branch's costliest misdiagnosis.
    ;; Normalized to a property, run through every substrate below.
    (20 shared (if (integerp (emacs-pid)) 1 0))
    (21 shared (let ((r (random 1000000)))
                 (if (and (integerp r) (>= r 0) (< r 1000000)) 1 0)))
    (22 shared (if (and (stringp (make-temp-name "x"))
                       (not (string= (make-temp-name "x") (make-temp-name "x"))))
                   1 0))

    ;; -- fboundp for a pinned list of load-bearing primitives.  This is
    ;; the substrate-divergence signature itself: the bare positional
    ;; FILE entry point does not pull in the same prelude `--load' does
    ;; (see the ADDENDA known divergence), and this is how many functions
    ;; that gap actually covers, named one at a time instead of folded
    ;; into a single aggregate count nobody can attribute.
    (23 shared (if (fboundp 'format) 1 0))
    (24 shared (if (fboundp 'princ) 1 0))
    (25 shared (if (fboundp 'prin1) 1 0))
    (26 shared (if (fboundp 'message) 1 0))
    (27 shared (if (fboundp 'intern-soft) 1 0))
    (28 shared (if (fboundp 'read-from-string) 1 0))
    (29 shared (if (fboundp 'require) 1 0))
    (30 shared (if (fboundp 'provide) 1 0))
    (31 shared (if (fboundp 'symbol-name) 1 0))
    (32 shared (if (fboundp 'match-data) 1 0))
    (33 shared (if (fboundp 'string-match) 1 0))
    ;; NeLisp-internal raw stdout primitive: host Emacs never has this
    ;; name, so it is standalone-only rather than diffed against (f).
    (34 standalone-only (if (fboundp 'nelisp--write-stdout-bytes) 1 0))

    ;; -- defvaralias, all four directions plus the documented return
    ;; value (THE nelix GATES, PART 2: `nelix-core.el:95' called this,
    ;; ordinary idiomatic Elisp, and NeLisp's standalone runtime had never
    ;; implemented it -- `void-function').  `shared': host Emacs aliases
    ;; the same way for the value cell, which is everything this form
    ;; checks; it never touches the function cell or plist, where
    ;; NeLisp's record-sharing implementation intentionally diverges from
    ;; host Emacs (see the `nl_sf_defvaralias' commentary in
    ;; `scripts/nelisp-standalone-build.el' for that trade-off).
    (35 shared (if (and (eq (defvaralias 'nelisp-parity-dva-a 'nelisp-parity-dva-b)
                            'nelisp-parity-dva-b)
                       (progn (setq nelisp-parity-dva-b 7)
                              (eq (symbol-value 'nelisp-parity-dva-a) 7))
                       (progn (setq nelisp-parity-dva-a 9)
                              (eq (symbol-value 'nelisp-parity-dva-b) 9)))
                  1 0))

    ;; -- unwind-protect (Task C, the survey's gap #6): three behavioral
    ;; forms, none of which the corpus exercised before.  All `shared' --
    ;; unwind-protect/condition-case/catch/throw ordering is standard
    ;; Elisp, pinned against host, not a NeLisp-only behavior.
    ;;
    ;; 36: cleanup runs on an error escaping the protected body, BEFORE the
    ;; error reaches an enclosing `condition-case' handler -- the cleanup
    ;; fires during unwind, not after the handler resumes normal flow.
    ;; `log' ends up (caught cleanup): cleanup pushed first, caught second.
    (36 shared (let ((log nil))
                 (if (progn
                       (condition-case nil
                           (unwind-protect (error "boom")
                             (setq log (cons 'cleanup log)))
                         (error (setq log (cons 'caught log))))
                       (equal log '(caught cleanup)))
                     1 0)))

    ;; 37: `throw' crossing an unwind-protect to an OUTER `catch' still
    ;; runs the cleanup -- a throw-based non-local exit, not the
    ;; error-based one form 36 and form 16 (condition-case vs. an
    ;; enclosing catch) already cover.  `catch' must not see `thrown'
    ;; before `cleanup' has run.
    (37 shared (let ((log nil))
                 (if (progn
                       (catch 'outer
                         (unwind-protect (throw 'outer 'thrown)
                           (setq log (cons 'cleanup log))))
                       (equal log '(cleanup)))
                     1 0)))

    ;; 38: nested unwind-protect cleanup order is LIFO -- the innermost
    ;; frame's cleanup runs first, so `log' ends up (outer inner): `inner'
    ;; pushed first (innermost cleanup, closest to the error), `outer'
    ;; pushed second as unwinding continues outward.  `condition-case'
    ;; here only swallows the error so the form reduces to 0/1; the
    ;; primitive under test is unwind-protect ordering, not error
    ;; handling, so `ignore-errors' is deliberately avoided -- it is a
    ;; prelude macro, not a core primitive, and using it here would
    ;; conflate "is ignore-errors defined" with "is nesting ordered
    ;; right" in a single finding.
    (38 shared (let ((log nil))
                 (if (progn
                       (condition-case nil
                           (unwind-protect
                               (unwind-protect (error "boom")
                                 (setq log (cons 'inner log)))
                             (setq log (cons 'outer log)))
                         (error nil))
                       (equal log '(outer inner)))
                     1 0)))

    ;; -- Doc 186 P0/P1: char-table constructor/accessor layer.  `shared':
    ;; char-tables exist in stock Emacs too, and these are the doc's own
    ;; §6.2 parity pins -- construct + `char-table-p' (39), and `aref's
    ;; default-value fallback (40).
    (39 shared (if (char-table-p (make-char-table 'test)) 1 0))
    (40 shared (if (eq (aref (make-char-table 'test 'D) ?a) 'D) 1 0))

    ;; -- Doc 191 (hot code reload) Phase 1: live `defun' redefinition is
    ;; ordinary Elisp semantics, not a NeLisp-only claim, so both directions
    ;; belong in the shared corpus rather than only in the standalone-reader
    ;; smoke that pins the same case list end-to-end
    ;; (`nelisp-standalone--reader-defun-redefine-smoke').
    ;;
    ;; integration/wave4 merge 7/9: renumbered from this branch's own 39/40
    ;; to 41/42 -- feat/char-table-elisp-layer (merged 6/9) already claimed
    ;; 39/40 for its own §6.2 parity pins.  Per the integration playbook,
    ;; indices are never reused for a different form, so the char-table
    ;; pair keeps 39/40 and this pair moves up instead of either one being
    ;; dropped.  See this merge commit's body for the accepted-ledger
    ;; regeneration this renumbering required.
    ;;
    ;; 41: a call BY NAME always re-resolves and sees a later redefinition
    ;; (`(nelisp-parity-redef-fn)' -> 2), but a function object CAPTURED
    ;; before the redefinition (`captured', via `symbol-function') is a
    ;; snapshot and keeps running the old body (`(funcall captured)' -> 1)
    ;; -- Doc 191 §4's "interesting case", and the one it predicted would
    ;; NOT see the update.
    (41 shared (progn
                 (defun nelisp-parity-redef-fn () 1)
                 (let ((captured (symbol-function 'nelisp-parity-redef-fn)))
                   (defun nelisp-parity-redef-fn () 2)
                   (if (and (= (funcall captured) 1)
                            (= (nelisp-parity-redef-fn) 2))
                       1 0))))

    ;; 42: the opposite of 41's stale half -- a closure that calls the
    ;; redefined name BY NAME internally (rather than holding a captured
    ;; function object) re-resolves on every call, so it DOES see a later
    ;; redefinition.  Both 41 and 42 start from "a closure captured before
    ;; a reload"; which way it goes depends on whether the closure captured
    ;; the function object itself or only a call to it by name -- Doc 191
    ;; §4 keeps the two cases separate for exactly this reason.
    (42 shared (progn
                 (defun nelisp-parity-redef-target () 10)
                 (defun nelisp-parity-redef-make-closure ()
                   (lambda () (nelisp-parity-redef-target)))
                 (let ((closure (nelisp-parity-redef-make-closure)))
                   (let ((before (funcall closure)))
                     (defun nelisp-parity-redef-target () 20)
                     (if (and (= before 10) (= (funcall closure) 20))
                         1 0)))))

    ;; -- Doc 190 Phase A (bignums): a numeric literal one past
    ;; `most-positive-fixnum' is host-comparable -- real GNU Emacs (27+)
    ;; promotes it to a genuine bignum, `integerp'/comparison included,
    ;; the same contract Doc 190 Phase A gives NeLisp.  2305843009213693952
    ;; = 2^61 is `most-positive-fixnum' + 1 on BOTH substrates' 64-bit
    ;; builds (Doc 190 §1.1: matching Emacs's own 61-bit-magnitude fixnum
    ;; width bit for bit), so this is not a NeLisp-specific constant.
    ;;
    ;; 43: comparison across the fixnum/bignum boundary.
    (43 shared (if (> 2305843009213693952 most-positive-fixnum) 1 0))
    ;; 44: prin1/read round-trip preserves the exact value.
    (44 shared (if (equal 2305843009213693952
                          (car (read-from-string (prin1-to-string 2305843009213693952))))
                   1 0))

    ;; -- Doc 190 Phase B (bignums, arithmetic core, 2026-08-23): `+'/`-'/
    ;; `*' promotion and demotion are now host-comparable too -- real GNU
    ;; Emacs (27+) promotes a fixnum-boundary `+'/`-'/`*' overflow to a
    ;; bignum and demotes back to a fixnum once the magnitude re-fits, the
    ;; same contract Doc 190 Phase B gives NeLisp.  Values host-verified
    ;; (GNU Emacs 30.1, 2026-08-23).
    ;;
    ;; 45: exact promoted sum, `(+ most-positive-fixnum 1)'.
    (45 shared (if (= (+ most-positive-fixnum 1) 2305843009213693952) 1 0))
    ;; 46: exact bignum*bignum (genuine multi-limb on the NeLisp side --
    ;; most-positive-fixnum squared needs 3 32-bit limbs).
    (46 shared (if (= (* most-positive-fixnum most-positive-fixnum)
                      5316911983139663487003542222693990401)
                   1 0))
    ;; 47: demotion -- a bignum-producing op followed by one that brings
    ;; the magnitude back under 2^61 must equal (and, on the NeLisp side,
    ;; retag as) a plain fixnum again.  `fixnump' is host-only (not in
    ;; this runtime's predicate table, Doc 190 Phase A's own §6.1 scope),
    ;; so this entry checks the VALUE identity every substrate can
    ;; express; the NeLisp-only tag check (`bignump') lives in
    ;; `scripts/standalone-bignum-smoke.el' instead.
    (47 shared (if (= (- (+ most-positive-fixnum 1) 1) most-positive-fixnum) 1 0))

    ;; -- `random' REPEATED (2026-09-04).  Entry 21 above calls it ONCE,
    ;; and once is what let this through: the prelude LCG multiplied its
    ;; 31-bit state by 1103515245 in one step, and the product only leaves
    ;; the fixnum range for states above 2089573565 -- reached on the 24th
    ;; call of a fresh process, from the fixed seed, every time.  Past that
    ;; the intermediate is a tag-13 bignum and `logand' refuses it, so
    ;; `random' SIGNALLED rather than returning a bad number: every AOT
    ;; artifact compile big enough to name 24 temp files died with
    ;; `Wrong type argument: integer-or-marker-p, 2349124342504958400'.
    ;; 64 calls crosses that boundary with margin on every substrate.
    (48 shared (let ((ok 1) (i 0) (r nil))
                 (while (< i 64)
                   (setq r (random 1000000))
                   (if (and (integerp r) (>= r 0) (< r 1000000))
                       nil
                     (setq ok 0))
                   (setq i (1+ i)))
                 ok))
    ;; -- Native eq-only plist walk and interpreted predicate fallback.
    (49 shared (if (null (plist-get (list (copy-sequence "k") 1)
                                    (copy-sequence "k"))) 1 0))
    (51 shared (if (null (plist-get '(a 1 . tail) 'z)) 1 0))
    (52 shared (if (= (plist-get '("KEY" 7) "key" 'string-equal-ignore-case) 7) 1 0))
    (53 standalone-only
        (let ((table (make-vector 3 nil)))
          (nelisp--raw-aset table 0 'old)
          (if (and (nelisp--char-table-vector-bridge-p)
                   (eq (nelisp--raw-aref table 0) 'old)
                   (eq (nelisp--raw-aset table 2 'new) 'new)
                   (eq (nelisp--raw-aref table 2) 'new))
              1 0)))
    ;; F1 interpreter oracle: boxed function calls preserve object identity.
    (54 shared (if (let* ((shared (vector 11))
        (input (cons shared shared))
        (result (funcall (lambda (x) (cons (car x) (cdr x))) input)))
   (aset shared 0 19)
   (and (eq (car result) (cdr result)) (= (aref (car result) 0) 19))) 1 0))
    ;; U2a fixed-arity primitives share the VM object/value stores.
    (55 shared (if (equal (let ((xs (list 'first 'second)) (v (vector 'old 'tail)))
  (set 'u2a-parity-value 41)
  (fset 'u2a-parity-function '(lambda (x) x))
  (put 'u2a-parity-value 'key 'property)
  (aset v 0 'new)
  (list (nth 1 xs) (eq (memq 'second xs) (cdr xs)) (length xs) (aref v 0)
        (symbol-value 'u2a-parity-value) (symbol-function 'u2a-parity-function)
        (get 'u2a-parity-value 'key) (substring "abcd" 1 3))) '(second t 2 new 41 (lambda (x) x) property "bc")) 1 0))
    ;; U5 stack cell edits preserve boxed identity in the existing VM.
    (56 shared (if (let* ((left (vector 'left)) (right (cons 'right 'tail))
        (replace (make-byte-code 514 (unibyte-string 178 1 135) [] 2))
        (drop (make-byte-code 514 (unibyte-string 178 0 135) [] 2))
        (keep (make-byte-code 514 (unibyte-string 182 129 135) [] 2)))
      (and (eq (funcall replace left right) right)
           (eq (funcall drop left right) left)
           (eq (funcall keep left right) right))) 1 0))
    ;; U2c pins the exact opcode values, truncating division/remainder,
    ;; predicate booleans and destructive dotted-tail identity.
    (57 shared (if
        (let ((maximum (make-byte-code 514 (unibyte-string 93 135) [] 2))
              (minimum (make-byte-code 514 (unibyte-string 94 135) [] 2))
              (quotient (make-byte-code 514 (unibyte-string 165 135) [] 2))
              (remainder (make-byte-code 514 (unibyte-string 166 135) [] 2))
              (numeric (make-byte-code 257 (unibyte-string 167 135) [] 1))
              (integer (make-byte-code 257 (unibyte-string 168 135) [] 1))
              (join (make-byte-code 514 (unibyte-string 164 135) [] 2))
              (left (cons 'head 'dotted)) (right (list 'tail)))
          (and (equal (list (funcall maximum 7 9) (funcall minimum 7 9)
                            (funcall quotient -7 2) (funcall quotient 7 2.0)
                            (funcall remainder -7 2) (funcall numeric 2.0)
                            (funcall integer 2.0)) '(9 7 -3 3.5 -1 t nil))
               (eq (funcall join left right) left) (eq (cdr left) right))) 1 0))
    ;; U7a: the VM resolves a varbind alias before creating its dynamic cell.
    (58 shared (if
        (let ((target (intern "u7a-parity-target"))
              (alias (intern "u7a-parity-alias")))
          (set target nil)
          (makunbound target)
          (defvaralias alias target)
          (let ((fn (make-byte-code 257 (unibyte-string 24 8 41 135) (vector alias) 1)))
            (and (eq (funcall fn 'inside) 'inside) (not (boundp target))))) 1 0))
    ;; U8r: unmatched and nil-tag throws signal at the throw site.
    (59 shared (if (equal
        (list (condition-case e (throw 'missing 5) (no-catch e))
              (condition-case e (catch nil (throw nil 5)) (no-catch e))
              (catch 'outer (catch 'inner (throw 'outer 7))))
        '((no-catch missing 5) (no-catch nil 5) 7)) 1 0))
    ;; File bytes C0/C1 must not be interpreted as internal byte8 escapes.
    ;; Use explicit ambient function cells for file/buffer primitives that
    ;; source-fallback has not imported into its own function table.
    (60 shared (let* ((file (funcall (symbol-function 'make-temp-file) "literal-parity-"))
                      (bytes (funcall (symbol-function 'unibyte-string) 0 13 10 192 193 128 255 192))
                      (previous (funcall (symbol-function 'current-buffer)))
                      (coding (funcall (symbol-function 'symbol-value) 'coding-system-for-write))
                      (buffer (generate-new-buffer " *literal-parity*")))
                 (unwind-protect
                     (progn
                       (funcall (symbol-function 'set) 'coding-system-for-write 'no-conversion)
                       (funcall (symbol-function 'write-region) bytes nil file nil 'silent)
                       (funcall (symbol-function 'set-buffer) buffer)
                       (funcall (symbol-function 'set-buffer-multibyte) nil)
                       (funcall (symbol-function 'insert-file-contents-literally) file)
                       (if (equal (buffer-string) bytes) 1 0))
                   (funcall (symbol-function 'set-buffer) previous)
                   (funcall (symbol-function 'set) 'coding-system-for-write coding)
                   (kill-buffer buffer)
                   (delete-file file))))
    ;; Large secure-hash inputs use iterative native string copying.
    (61 shared (if (equal (secure-hash 'sha256 (make-string 1048576 97))
                          "9bc1b2a288b26af7257a36277ae3816a7d4f16e89c1e7e77d0a5c48bad62b360") 1 0))
    ;; Host autoload exports contain portable docs and quoted metadata.
    (62 shared
        (unwind-protect
            (progn
              (autoload 'nelisp-parity-portable-autoload '"missing-library"
                        '"Portable doc." 'nil 'macro)
              (if (equal (cdr (symbol-function 'nelisp-parity-portable-autoload))
                         '("missing-library" "Portable doc." nil macro)) 1 0))
          (fmakunbound 'nelisp-parity-portable-autoload)))
    (63 shared
        (let* ((text (copy-sequence "line\n\"quoted\""))
               (node (list 'extern-call 'callee text 'env 'ticket 0 0 0 0))
               (tree (list node node))
               (print-length nil) (print-level nil) (print-circle nil)
               (print-quoted t) (print-escape-newlines t)
               (before (prin1-to-string tree))
               (shared (let ((nelisp--prn-call-cache (make-vector 4096 nil)))
                         (prin1-to-string tree))))
          (aset text 0 ?x)
          (if (and (equal before shared)
                   (not (equal before (let ((nelisp--prn-call-cache (make-vector 4096 nil)))
                                        (prin1-to-string tree))))) 1 0)))
    ;; Byte builders used by SQLite/worklog must remain unibyte after aset.
    (64 shared
        (let ((s (string-as-unibyte (make-string 1 0))))
          (aset s 0 233)
          (if (and (= (aref s 0) 233) (= (length s) 1)
                   (= (string-bytes s) 1) (not (multibyte-string-p s))
                   (= (aref (string-to-multibyte s) 0) 4194281)) 1 0)))
    (65 shared
        (let* ((raw (symbol-name (read (string-as-unibyte "#:raw-byte-name"))))
               (multi (symbol-name (read (string-to-multibyte "#:multi-name")))))
          (aset raw 0 233)
          (if (and (= (aref raw 0) 233) (not (multibyte-string-p raw))
                   (multibyte-string-p multi)
                   (condition-case nil (progn (aset multi 0 233) nil)
                     (error t))) 1 0)))
    (66 shared
        (let ((s (format (string-as-unibyte "key-%d/%s")
                         42 (number-to-string 123))))
          (if (and (equal s "key-42/123") (not (multibyte-string-p s))) 1 0)))
    ;; WORD global reads retain the owned object across the next callout.
    (70 shared
        (let* ((pg-word-cell (make-symbol "global-word-cell"))
               (pg-word-other (make-symbol "global-word-other"))
               (pg-word-value (vector 'global-word-value)))
          (set pg-word-cell pg-word-value)
          (set pg-word-other (vector 'scratch))
          (let ((pg-word-held (symbol-value pg-word-cell))
                (pg-word-observed (symbol-value pg-word-other)))
            (if (and (eq pg-word-held pg-word-value)
                     (eq (aref pg-word-observed 0) 'scratch)
                     (eq (symbol-value pg-word-cell) pg-word-value)) 1 0))))
    (67 shared
        (progn
          (makunbound 'ps-corpus-shadow)
          (let ((ps-corpus-current
                 (eval '(let ((ps-corpus-shadow 7))
                          (defvar ps-corpus-shadow 9)
                          ps-corpus-shadow) nil)))
            (if (and (= ps-corpus-current 7)
                     (boundp 'ps-corpus-shadow)
                     (= ps-corpus-shadow 9)) 1 0))))
    (68 shared
        (if (equal (condition-case e (eval '(setq :prim-integ-keyword 9))
                     (error e))
                   '(setting-constant :prim-integ-keyword)) 1 0))
    (69 shared
        (if (equal (condition-case e (sort (list 2 1) 12) (error e))
                   '(invalid-function 12)) 1 0))
    ;; Doc 216 S4: one captured vector/record/char-table graph survives GC.
    ;; Switch 28 precedes construction; unwind 29 restores native-stack scanning.
    (71 shared
        (if (equal
             (progn
               (put 'whv-parity-table 'char-table-extra-slots 1)
               (unwind-protect
                   (progn
                     (when (fboundp 'nelisp--debug-switch) (nelisp--debug-switch 28))
                     (eval
                      '(let* ((type (make-symbol "whv-record-type"))
                              (reader
                               (let* ((shared (vector (cons 'seed nil) 17))
                                      (object (make-record type 2 nil))
                                      (parent (make-char-table 'whv-parent shared))
                                      (table (make-char-table 'whv-parity-table nil))
                                      (pair (cons shared object)))
                                 (aset object 1 shared)
                                 (aset object 2 table)
                                 (set-char-table-parent table parent)
                                 (set-char-table-extra-slot table 0 (vector object shared))
                                 (aset table 97 shared)
                                 (aset table 144470 pair)
                                 (aset table 200 table)
                                 (lambda (operation)
                                   (when (eq operation 'change)
                                     (aset object 0 17)
                                     (aset object 1 nil)
                                     (unless (and (eq (aref object 0) 17) (null (aref object 1)))
                                       (error "WHV record mutation before GC: %S %S"
                                              (aref object 0) (aref object 1)))
                                     (garbage-collect)
                                     (unless (and (eq (aref object 0) 17) (null (aref object 1)))
                                       (error "WHV record mutation after GC: %S %S"
                                              (aref object 0) (aref object 1)))
                                     (aset object 0 type)
                                     (aset object 1 shared)
                                     (aset (aref object 1) 1 29)
                                     (setcar (aref shared 0) 'changed))
                                   (list (eq (aref object 0) type)
                                         (eq (car pair) (aref object 1))
                                         (eq (cdr pair) object)
                                         (eq (aref table 97) shared)
                                         (eq (aref table 98) shared)
                                         (eq (aref table 144470) pair)
                                         (eq (aref table 200) table)
                                         (eq (aref (char-table-extra-slot table 0) 0) object)
                                         (eq (aref (char-table-extra-slot table 0) 1) shared)
                                         (eq (catch 'whv-result (throw 'whv-result shared)) shared)
                                         (eq (apply #'identity (list (aref object 1))) shared)
                                         (funcall (lambda (frame-value)
                                            (garbage-collect)
                                            (eq frame-value pair)) pair)
                                         (aref shared 1) (car (aref shared 0)))))))
                         (dotimes (_ 4) (garbage-collect))
                         (funcall reader 'change)
                         (dotimes (_ 4) (garbage-collect))
                         (list (funcall reader 'read)
                               (condition-case e (aref (vector 17) 3) (error e))
                               (condition-case e (make-vector -1 nil) (error e))
                               (condition-case e (char-table-subtype 17) (error e))
                               (condition-case e (aref (make-record 'whv-bounds 1 nil) -1) (error e))
                               (condition-case e (aref (make-record 'whv-bounds 1 nil) 2) (error e))
                               (condition-case e (unibyte-string []) (error e))
                               (condition-case e (char-table-range (make-char-table 'x nil) (cons [] 65)) (error e))
                               (condition-case e (char-table-range (make-char-table 'x nil) (cons 65 [])) (error e))))
                      t)
                     )
                 (when (fboundp 'nelisp--debug-switch) (nelisp--debug-switch 29))))
             (quote ((t t t t t t t t t t t t 29 changed) (args-out-of-range [17] 3) (wrong-type-argument wholenump -1) (wrong-type-argument char-table-p 17) (args-out-of-range #s(whv-bounds nil) -1) (args-out-of-range #s(whv-bounds nil) 2) (wrong-type-argument integerp []) (wrong-type-argument characterp []) (wrong-type-argument characterp [])))) 1 0))
    ;; Doc 216 S4.2: escaped sibling cells survive frame reuse, collection,
    ;; nested throws and an intervening condition-case without losing aliasing.
    (72 shared
        (if (equal
             (eval
              '(let ((events nil) (pair nil) (held nil))
                 (setq pair
                       (funcall
                        (lambda ()
                          (let ((cell (list 'initial)))
                            (list (lambda () cell)
                                  (lambda (value) (setq cell value)))))))
                 (dotimes (i 16)
                   (let ((cell (list 'pressure i))) (car cell)))
                 (garbage-collect)
                 (let ((before (funcall (car pair))))
                   (funcall (cadr pair) (list 'updated 7))
                   (setq held
                         (catch 'whf-corpus72-return
                           (condition-case data
                               (funcall
                                (lambda (argument)
                                  (let ((retained (list argument)))
                                    (unwind-protect
                                        (funcall
                                         (lambda ()
                                           (throw 'whf-corpus72-return
                                                  (lambda ()
                                                    (list (car retained)
                                                          (funcall (car pair)))))))
                                      (setq events (cons 'unwound events)))))
                                19)
                             (error (list 'unexpected data)))))
                   (garbage-collect)
                   (let ((after (funcall (car pair)))
                         (escaped (funcall held)))
                     (funcall (cadr pair) (list 'final 11))
                     (garbage-collect)
                     (list before after escaped (funcall held) events
                           (condition-case data
                               (funcall
                                (lambda (argument)
                                  (let ((owned (list argument)))
                                    (garbage-collect)
                                    (funcall
                                     (lambda ()
                                       (signal 'error (list 'frame (car owned)))))))
                                23)
                             (error data))))))
              t)
             '((initial) (updated 7) (19 (updated 7)) (19 (final 11))
               (unwound) (error frame 23)))
            1 0))

    ;; Shared AOT parser identities must match GNU across target backends.
    (73 shared (if (and (= (logand) -1) (= (logior) 0) (= (logxor) 0)
                        (= (logand -1 15 6) 6) (= (logior 1 2 4) 7)
                        (= (logxor 7 3 1) 5)) 1 0))

    ;; -- Text-property fast paths: interval boundaries, redefinition,
    ;; buffer-local values and a negative lookup control.
    (74 shared
        (with-temp-buffer
          (insert "abcdef")
          (put-text-property 2 5 'face 'bold)
          (put-text-property 2 5 'sample 'value)
          (if (and (eq (get-text-property 1 'face) nil)
                   (eq (get-text-property 3 'face) 'bold)
                   (eq (plist-get (text-properties-at 4) 'face) 'bold)
                   (eq (plist-get (text-properties-at 4) 'sample) 'value)
                   (= (next-single-property-change 2 'face) 5))
              1 0)))
    (75 shared
        (let ((original (symbol-function 'text-properties-at)) result)
          (unwind-protect
              (progn
                (fset 'text-properties-at (lambda (&rest _) 'redefined))
                (setq result (eq (text-properties-at 1) 'redefined)))
            (fset 'text-properties-at original))
          (if result 1 0)))
    (76 shared
        (let ((original (symbol-function 'get-text-property)) result)
          (unwind-protect
              (progn
                (fset 'get-text-property (lambda (&rest _) 'redefined))
                (setq result (eq (get-text-property 1 'face) 'redefined)))
            (fset 'get-text-property original))
          (if result 1 0)))
    (77 shared
        (let ((original (symbol-function 'next-single-property-change)) result)
          (unwind-protect
              (progn
                (fset 'next-single-property-change (lambda (&rest _) 77))
                (setq result (= (next-single-property-change 1 'face) 77)))
            (fset 'next-single-property-change original))
          (if result 1 0)))
    (78 shared
        (let ((a (generate-new-buffer " *tp-a*"))
              (b (generate-new-buffer " *tp-b*")) result)
          (unwind-protect
              (progn
                (with-current-buffer a
                  (insert "abc") (put-text-property 1 3 'sample 'left))
                (with-current-buffer b
                  (insert "abc") (put-text-property 1 3 'sample 'right))
                (setq result
                      (and (eq (get-text-property 2 'sample a) 'left)
                           (eq (get-text-property 2 'sample b) 'right)
                           (null (get-text-property 2 'absent a))
                           (null (text-properties-at 3 a)))))
            (kill-buffer a) (kill-buffer b))
          (if result 1 0)))
    (79 shared
        (let ((original (symbol-function 'buffer-live-p)) result)
          (unwind-protect
              (progn
                (fset 'buffer-live-p (lambda (&rest _) 'redefined))
                (setq result (eq (buffer-live-p nil) 'redefined)))
            (fset 'buffer-live-p original))
          (if result 1 0)))
    (80 shared
        (let ((b (generate-new-buffer " *live-control*")) result)
          (setq result (and (buffer-live-p b)
                            (not (buffer-live-p nil))
                            (progn (kill-buffer b) (not (buffer-live-p b)))))
          (if result 1 0)))

    ;; -- Change notification preserves before/after order, local hook order,
    ;; and the inhibit-modification-hooks dynamic binding; the suppressed edit
    ;; still changes text and does not generate a hook event.
    (81 shared
        (with-temp-buffer
          (let ((events nil))
            (insert "a")
            (setq-local before-change-functions
                        (list (lambda (&rest _) (setq events (append events '(before-1))))
                              (lambda (&rest _) (setq events (append events '(before-2)))))
                        after-change-functions
                        (list (lambda (&rest _) (setq events (append events '(after-1))))
                              (lambda (&rest _) (setq events (append events '(after-2))))))
            (insert "b")
            (let ((inhibit-modification-hooks t)) (insert "c"))
            (insert "d")
            (if (and (equal events '(before-1 before-2 after-1 after-2
                                     before-1 before-2 after-1 after-2))
                     (equal (buffer-string) "abcd"))
                1 0))))
    (82 shared
        (with-temp-buffer
          (let ((events nil))
            (insert "a")
            (setq-local before-change-functions
                        (list (lambda (&rest _) (setq events (cons 'before events))))
                        after-change-functions
                        (list (lambda (&rest _) (setq events (cons 'after events)))))
            (let ((inhibit-modification-hooks t)) (insert "b"))
            (if (and (null events) (equal (buffer-string) "ab")) 1 0))))
    (83 shared
        (progn
          (put 'par-tp-category 'sample 'inherited)
          (let ((char-property-alias-alist '((alias sample))))
            (with-temp-buffer
              (insert "abcd")
              (put-text-property 1 2 'sample nil)
              (put-text-property 2 3 'category 'par-tp-category)
              (put-text-property 3 4 'sample 'direct)
              (put-text-property 4 5 'other 'secondary)
              (if (and (eq (text-property-any 1 5 'sample nil) 1)
                       (eq (text-property-any 1 5 'sample 'inherited) 2)
                       (null (text-property-any 1 5 'alias 'inherited))
                       (eq (text-property-any 1 5 'alias 'direct) 3)
                       (eq (text-property-not-all 1 5 'sample nil) 2)
                       (null (text-property-any 4 5 'sample 'inherited))
                       (null (text-property-not-all 1 2 'sample nil))
                       (eq (let ((char-property-alias-alist '((alias other))))
                             (get-text-property 4 'alias))
                           'secondary))
                  1 0)))))
    (84 shared
        (let ((a (generate-new-buffer " *par-narrow-a*"))
              (b (generate-new-buffer " *par-narrow-b*"))
              (dead (generate-new-buffer " *par-narrow-dead*"))
              marker result)
          (unwind-protect
              (progn
                (with-current-buffer a
                  (insert "abcd")
                  (put-text-property 2 4 'sample 'inside)
                  (setq marker (copy-marker 1))
                  (narrow-to-region 2 4))
                (with-current-buffer b (insert "wxyz") (narrow-to-region 2 4))
                (with-current-buffer dead
                  (insert "dead")
                  (put-text-property 1 3 'sample 'dead-value))
                (kill-buffer dead)
                (setq result
                      (and (equal (with-current-buffer a (text-properties-at 2))
                                  '(sample inside))
                           (eq (with-current-buffer a
                                 (condition-case nil (text-properties-at 1)
                                   (error 'args-out-of-range)))
                               'args-out-of-range)
                           (eq (condition-case nil (text-properties-at marker a)
                                 (error 'args-out-of-range))
                               'args-out-of-range)
                           (eq (condition-case nil (text-properties-at 1 b)
                                 (error 'args-out-of-range))
                               'args-out-of-range)
                           (null (text-properties-at 1 dead))))
                (if result 1 0))
            (when marker (set-marker marker nil))
            (when (buffer-live-p a) (kill-buffer a))
            (when (buffer-live-p b) (kill-buffer b))
            (when (buffer-live-p dead) (kill-buffer dead)))))
    (85 shared
        (with-temp-buffer
          (let (events)
            (insert "a")
            (setq-local after-change-functions
                        (list (lambda (beg end len)
                                (setq events (cons (list beg end len) events)))))
            (combine-after-change-calls
              (insert "bc")
              (insert "de"))
            (insert "f")
            (if (and (equal (nreverse events) '((2 6 0) (6 7 0)))
                     (equal (buffer-string) "abcdef"))
                1 0))))
    ;; Relative interval descent must retain boundaries and property splits.
    (86 shared
        (with-temp-buffer
          (insert "abcdefghijklmnopq")
          (put-text-property 1 4 'face 'a)
          (put-text-property 4 9 'face 'b)
          (put-text-property 9 13 'face 'c)
          (put-text-property 13 18 'face 'd)
          (let ((ok t))
            (dotimes (i 17)
              (let ((expected (cond ((< i 3) 'a) ((< i 8) 'b)
                                    ((< i 12) 'c) (t 'd))))
                (unless (eq (get-text-property (1+ i) 'face) expected)
                  (setq ok nil))))
            (unless (and (= (next-single-property-change 1 'face nil 18) 4)
                         (= (next-single-property-change 4 'face nil 18) 9)
                         (= (next-single-property-change 9 'face nil 18) 13)
                         (= (next-single-property-change 13 'face nil 18) 18)
                         (null (text-properties-at 18)))
              (setq ok nil))
            (remove-text-properties 5 7 '(face nil))
            (put-text-property 2 16 'sample t)
            (dotimes (i 17)
              (let* ((pos (1+ i))
                     (expected (cond ((and (>= pos 5) (< pos 7)) nil)
                                     ((< pos 4) 'a) ((< pos 9) 'b)
                                     ((< pos 13) 'c) (t 'd))))
                (unless (eq (get-text-property pos 'face) expected)
                  (setq ok nil))))
            (if ok 1 0))))
    ;; Clipped string properties retain single-run and multi-run boundaries.
    (87 shared
        (let ((text (copy-sequence "abcdefghij")) results)
          (put-text-property 0 6 'face 'a text)
          (put-text-property 8 10 'face 'b text)
          (dolist (range '((1 3) (0 6) (5 9) (6 6) (7 10)))
            (let ((out (substring text (car range) (cadr range))) values)
              (dotimes (i (length out))
                (push (get-text-property i 'face out) values))
              (push (list (length out) (nreverse values)) results)))
          (if (equal (nreverse results)
                     '((2 (a a)) (6 (a a a a a a)) (4 (a nil nil b))
                       (0 nil) (3 (nil b b)))) 1 0)))
    ))

(provide 'nelisp-substrate-parity-corpus)

;;; nelisp-substrate-parity-corpus.el ends here
