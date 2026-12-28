;;; nelisp-stdlib-plist-str.el --- Sweep 9 G4 plist + simple string  -*- lexical-binding: t; byte-compile-warnings: (not redefine); -*-

;; Compile-time hints for runtime-provided names (no-ops when evaluated).
(declare-function nelisp--casify-fast "ext:nelisp-runtime")
(declare-function nelisp--check-plist "ext:nelisp-runtime")
(declare-function nelisp--check-string "ext:nelisp-runtime")
(declare-function nelisp--compare-strings-subarray "ext:nelisp-runtime")
(declare-function nelisp--concat-ints "ext:nelisp-runtime")
(declare-function nelisp--format-float-body "ext:nelisp-runtime")
(declare-function nelisp--make-mut-string "ext:nelisp-runtime")
(declare-function nelisp--signal-wrong-type "ext:nelisp-runtime")
(declare-function nelisp-casetab--get-extra-slot "ext:nelisp-runtime")
(declare-function nelisp-casetab--ref "ext:nelisp-runtime")
(declare-function nl-jit-call-out-1 "ext:nelisp-runtime")
(declare-function nl-jit-call-out-2 "ext:nelisp-runtime")
(declare-function unibyte-string-p "ext:nelisp-runtime")
(defvar nelisp-casetab--native-extra)

(unless (fboundp 'nelisp--check-plist)
  (defun nelisp--check-plist (x)
    (unless (listp x) (signal 'wrong-type-argument (list 'plistp x)))
    x))

(defun plist-member (plist key &optional predicate)
  (nelisp--check-plist plist)
  (let ((cur plist) (found nil))
    (if predicate
        (while (and cur (not found))
          (if (funcall predicate (car cur) key) (setq found cur)
            (setq cur (cdr (cdr cur)))))
      (while (and cur (not found))
        (if (eq (car cur) key) (setq found cur)
          (setq cur (cdr (cdr cur))))))
    found))

(defun plist-get (plist key &optional predicate)
  ;; Emacs's `plist-get' ANSWERS NIL for a malformed plist, while
  ;; `plist-member' and `plist-put' signal `plistp'.  Checking all three "for
  ;; consistency" would be consistent with each other and wrong against
  ;; Emacs.  The early return is needed because the walk calls `car', and
  ;; `car' signals `listp' now -- so leniency has to be explicit rather than
  ;; inherited from a primitive that used to answer nil for anything.
  (unless (listp plist) (setq plist nil))
  (let ((cur plist) (found nil) (value nil))
    (if predicate
        (while (and cur (not found))
          (if (funcall predicate (car cur) key)
              (progn (setq found t) (setq value (car (cdr cur))))
            (setq cur (cdr (cdr cur)))))
      (while (and cur (not found))
        (if (eq (car cur) key)
            (progn (setq found t) (setq value (car (cdr cur))))
          (setq cur (cdr (cdr cur))))))
    value))

(defun plist-put (plist key value &optional predicate)
  (nelisp--check-plist plist)
  (let ((cur plist) (tail nil))
    (if predicate
        (while (and cur (not tail))
          (if (funcall predicate (car cur) key) (setq tail cur)
            (setq cur (cdr (cdr cur)))))
      (while (and cur (not tail))
        (if (eq (car cur) key) (setq tail cur)
          (setq cur (cdr (cdr cur))))))
    (if tail (progn (setcar (cdr tail) value) plist)
      (if (null plist) (cons key (cons value nil))
	(let ((end plist))
	  (while (cdr (cdr end)) (setq end (cdr (cdr end))))
	  (setcdr (cdr end) (cons key (cons value nil))) plist)))))

;; ---- macroexpand (Doc 47 self-host / compiler frontend) ----
;;
;; `defmacro' stores a macro as the function value `(macro CLOSURE)' (= a
;; two-element list: car `macro', cadr the macro CLOSURE).  `nelisp-aot-
;; compiler--preprocess-source' calls `(macroexpand FORM)' on every form it
;; does not structurally recognise, relying on (equal expanded form) to detect
;; "no expansion happened".  These reproduce host Emacs's contract:
;;   macroexpand-1  expands at most ONE level.
;;   macroexpand    expands repeatedly until the head is no longer a macro.
;; The macro CLOSURE is applied to FORM's UNEVALUATED args (= (cdr FORM)); the
;; result is the expansion, which is NOT evaluated.
(defun make-string (n ch &optional _multibyte)
  "Return a fresh string of N chars all set to CH (= int codepoint).
Result is mutable so callers may `aset' into it.  MULTIBYTE arg
accepted for API parity but ignored — NeLisp strings are always
the byte-as-char repr."
  (cond
   ((not (integerp n))
    (signal 'wrong-type-argument (list 'integerp n)))
   ((< n 0)
    (signal 'wrong-type-argument (list 'natnump n)))
   ((not (integerp ch))
    (signal 'wrong-type-argument (list 'characterp ch)))
   (t
    (nelisp--make-mut-string n ch))))

;; Rust-min batch 6r (2026-05-06): `concat' migrated from Rust to
;; elisp.  The previous `bi_concat' (~28 LOC) walked args, expanding
;; strings → chars + lists-of-ints, and appended into a Rust String.
;; Migration requires ONE new tiny primitive — `nelisp--concat-ints'
;; — that builds a `Sexp::Str' from a flat list of int chars
;; (= the irreducible "construct-a-string" sliver, since `concat'
;; itself was the previous primitive).
;;
;; The elisp dispatcher walks args, type-dispatches each (= stringp /
;; null / consp / else), accumulates the flat int-list, and calls
;; the primitive once at the end.  Bug-for-bug compat with the Rust
;; impl: nil args skipped, integerp char-codepoints accepted, lists
;; of ints accepted (= dotted tail signals listp), `make-string'-style
;; MutStr coerces via `aref' (= same as Sexp::MutStr branch in Rust).

(defun concat (&rest args)
  "Concatenate ARGS into a fresh string.  Each ARG may be a string
(chars copied), nil (skipped), or a list of int chars (each char
appended).  Other types signal `wrong-type-argument'."
  (let ((flat nil)
        (cur args))
    (while cur
      (let ((a (car cur)))
        (cond
         ((null a) nil)
         ((stringp a)
          (let ((i 0)
                (n (length a)))
            (while (< i n)
              (setq flat (cons (aref a i) flat))
              (setq i (1+ i)))))
         ((consp a)
          (let ((walker a))
            (while (consp walker)
              (let ((v (car walker)))
                (unless (integerp v)
                  (signal 'wrong-type-argument (list 'integerp v)))
                (setq flat (cons v flat))
                (setq walker (cdr walker))))
            (when walker
              (signal 'wrong-type-argument (list 'listp a)))))
         (t (signal 'wrong-type-argument (list 'sequencep a)))))
      (setq cur (cdr cur)))
    (nelisp--concat-ints (nreverse flat))))

;; Rust-min batch 6m (2026-05-06): `format' migrated from Rust to
;; elisp.  The previous `bi_format' (~200 LOC) + helpers (FormatSpec
;; struct, pad_field, fmt_int_with_sign, fmt_float_default) handled
;; spec parsing, flags/width/precision parsing, %s/%S/%c/%%/%d/%i/
;; %x/%X/%o/%b/%f/%F/%e/%E/%g/%G dispatch, sign + padding.  Of those,
;; ONLY the IEEE-754 float→string conversion genuinely needs Rust
;; (= the `{:.*}' / `{:.*e}' / `{:.*E}' format machinery is Grisu /
;; round-to-nearest, not reproducible in pure elisp without a 1000+
;; LOC dragon4 polyfill).  Everything else (= parser, padding, sign,
;; integer→radix-string via repeated `mod' / `/') is pure elisp.
;;
;; The Rust-side surface left after this batch:
;;   (nelisp--format-float-body CONV PREC X)
;;     CONV  — char codepoint integer (?f/?F/?e/?E/?g/?G)
;;     PREC  — non-negative integer (precision)
;;     X     — float OR integer (the magnitude — sign is added in elisp)
;;     => unsigned, unpadded body string
;;
;; Plus `truncate' (new tiny primitive) so `%d' on a float behaves
;; the same as before (= `as i64' = trunc-toward-zero).

(defun nelisp--format-int-abs-decimal (n)
  "Return the unsigned decimal digit-string of |N|.  N is an integer."
  (cond
   ((= n 0) "0")
   (t
    (let ((m (if (< n 0) (- n) n))
          (acc nil))
      (while (> m 0)
        (setq acc (cons (+ ?0 (mod m 10)) acc))
        (setq m (/ m 10)))
      (concat acc)))))

(defun nelisp--format-int-abs-radix (n base upcase)
  "Return the unsigned digit-string of |N| in BASE.
UPCASE non-nil → use A-Z for digits >= 10."
  (cond
   ((= n 0) "0")
   (t
    (let ((m (if (< n 0) (- n) n))
          (acc nil))
      (while (> m 0)
        (let ((d (mod m base)))
          (setq acc (cons (cond
                           ((< d 10) (+ ?0 d))
                           (upcase   (+ ?A (- d 10)))
                           (t        (+ ?a (- d 10))))
                          acc))
          (setq m (/ m base))))
      (concat acc)))))

(defun nelisp--format-pad (body width left-align zero-pad)
  "Pad BODY to WIDTH chars.  LEFT-ALIGN non-nil → pad on the right
with spaces.  ZERO-PAD non-nil → pad on the left with `0' (= and
keep any sign char at the front, padding after it)."
  (cond
   ((null width) body)
   (t
    (let ((blen (length body)))
      (cond
       ((>= blen width) body)
       (t
        (let* ((n (- width blen))
               (ch (if (and zero-pad (not left-align)) ?0 ?\s))
               (pad (make-string n ch)))
          (cond
           (left-align (concat body pad))
           ((and zero-pad
                 (> blen 0)
                 (or (eq (aref body 0) ?-) (eq (aref body 0) ?+)))
            (concat (substring body 0 1) pad (substring body 1)))
           (t (concat pad body))))))))))

(defun nelisp--format-int-with-sign (n plus space)
  "Return decimal string for integer N with sign prefix (`-'/`+'/` ').
PLUS / SPACE govern the non-negative case."
  (let ((abs-part (nelisp--format-int-abs-decimal n)))
    (cond
     ((< n 0) (concat "-" abs-part))
     (plus    (concat "+" abs-part))
     (space   (concat " " abs-part))
     (t       abs-part))))

(defun nelisp--format-int-radix (n conv sharp)
  "Format integer N in radix per CONV (= ?x / ?X / ?o / ?b).
SHARP non-nil → prepend the C-style 0x / 0X / 0o / 0b prefix.
Negative N renders as a minus sign + abs (= mathematical value,
not two's-complement) — matches the host Emacs / previous Rust
contract."
  (let* ((upcase (eq conv ?X))
         (base (cond ((or (eq conv ?x) (eq conv ?X)) 16)
                     ((eq conv ?o) 8)
                     ((eq conv ?b) 2)))
         (abs-part (nelisp--format-int-abs-radix n base upcase))
         (prefix (if sharp
                     (cond ((eq conv ?x) "0x")
                           ((eq conv ?X) "0X")
                           ((eq conv ?o) "0o")
                           ((eq conv ?b) "0b"))
                   "")))
    (if (< n 0)
        (concat "-" prefix abs-part)
      (concat prefix abs-part))))

(defun nelisp--format-coerce-int (arg)
  "Coerce ARG to an integer for %d/%i/%x/%X/%o/%b.  Float → trunc
toward zero; integer → identity; else signal `wrong-type-argument'."
  (cond
   ((integerp arg) arg)
   ((floatp arg) (truncate arg))
   (t (signal 'wrong-type-argument (list 'integerp arg)))))

(defun nelisp--format-coerce-num (arg)
  "Coerce ARG to a number for %f/%F/%e/%E/%g/%G.  Float / int →
identity; else signal `wrong-type-argument'."
  (cond
   ((floatp arg) arg)
   ((integerp arg) arg)
   (t (signal 'wrong-type-argument (list 'numberp arg)))))

(defun format (template &rest args)
  "Format TEMPLATE with ARGS honoring %[flags][width][.prec]conv (Doc 22 A7).
Width, left-justify (-), zero-pad (0), sign (+/space) and string precision
(.N) are applied in elisp.  Supports %s/%S/%c/%%/%d/%i/%x/%X/%o/%b/%f/%F/
%e/%E/%g/%G; only IEEE-754 float conversion goes through
`nelisp--format-float-body' (Rust)."
  (let ((i 0)
        (n (length template))
        (out nil)
        (arg-i 0))
    (while (< i n)
      (let ((c (aref template i)))
        (cond
         ((not (eq c ?%))
          (setq out (cons (string c) out))
          (setq i (1+ i)))
         (t
          (setq i (1+ i))
          (let ((left-align nil) (zero-pad nil) (plus nil)
                (space nil) (sharp nil) (width nil) (precision nil))
            ;; flags
            (let ((flag-cont t))
              (while (and flag-cont (< i n))
                (let ((pc (aref template i)))
                  (cond
                   ((eq pc ?-) (setq left-align t) (setq i (1+ i)))
                   ((eq pc ?0) (setq zero-pad t) (setq i (1+ i)))
                   ((eq pc ?+) (setq plus t) (setq i (1+ i)))
                   ((eq pc ?\s) (setq space t) (setq i (1+ i)))
                   ((eq pc ?#) (setq sharp t) (setq i (1+ i)))
                   (t (setq flag-cont nil))))))
            ;; width
            (let ((w 0) (any nil) (w-cont t))
              (while (and w-cont (< i n))
                (let ((d (aref template i)))
                  (cond
                   ((and (>= d ?0) (<= d ?9))
                    (setq w (+ (* w 10) (- d ?0)))
                    (setq any t)
                    (setq i (1+ i)))
                   (t (setq w-cont nil)))))
              (when any (setq width w)))
            ;; precision
            (when (and (< i n) (eq (aref template i) ?.))
              (setq i (1+ i))
              (let ((p 0) (p-cont t))
                (while (and p-cont (< i n))
                  (let ((d (aref template i)))
                    (cond
                     ((and (>= d ?0) (<= d ?9))
                      (setq p (+ (* p 10) (- d ?0)))
                      (setq i (1+ i)))
                     (t (setq p-cont nil)))))
                (setq precision p)))
            ;; conversion
            (cond
             ((>= i n) (setq out (cons "%" out)))
             (t
              (let ((conv (aref template i)))
                (setq i (1+ i))
                (cond
                 ((eq conv ?%) (setq out (cons "%" out)))
                 ((eq conv ?s)
                  (let* ((arg (nth arg-i args))
                         (b (if (stringp arg) arg (prin1-to-string arg))))
                    (setq arg-i (1+ arg-i))
                    (when precision
                      (setq b (substring b 0 (if (< precision (length b))
                                                 precision (length b)))))
                    (setq out (cons (nelisp--format-pad b width left-align zero-pad) out))))
                 ((eq conv ?S)
                  (let* ((arg (nth arg-i args))
                         (b (prin1-to-string arg)))
                    (setq arg-i (1+ arg-i))
                    (when precision
                      (setq b (substring b 0 (if (< precision (length b))
                                                 precision (length b)))))
                    (setq out (cons (nelisp--format-pad b width left-align zero-pad) out))))
                 ((or (eq conv ?d) (eq conv ?i))
                  (let* ((arg (nth arg-i args))
                         (special (and (floatp arg)
                                       (or (isnan arg)
                                           (and (not (= arg 0))
                                                (= arg (* 2 arg))))))
                         (m (unless special (nelisp--format-coerce-int arg)))
                         (b (if special
                                (let* ((raw (number-to-string arg))
                                       (negative (eq (aref raw 0) ?-))
                                       (sign (cond (negative "-")
                                                   (plus "+")
                                                   (space " ")
                                                   (t "")))
                                       (body (if (isnan arg) "nan" "inf")))
                                  (concat sign
                                          (make-string (max 0 (- (or precision 0) 3)) ?0)
                                          body))
                              (if (and (floatp arg) (zerop m) (eq precision 0))
                                  (if plus "+0" (if space " 0" "0"))
                                (nelisp--format-int-with-sign m plus space)))))
                    (setq arg-i (1+ arg-i))
                    (setq out (cons (nelisp--format-pad b width left-align
                                                         (and zero-pad (not special))) out))))
                 ((or (eq conv ?x) (eq conv ?X) (eq conv ?o) (eq conv ?b))
                  (let* ((arg (nth arg-i args))
                         (m (nelisp--format-coerce-int arg))
                         (b (if (and sharp (zerop m) precision)
                                (make-string precision ?0)
                              (nelisp--format-int-radix m conv
                                                        (and sharp (not (zerop m)))))))
                    (setq arg-i (1+ arg-i))
                    (setq out (cons (nelisp--format-pad b width left-align zero-pad) out))))
                 ((eq conv ?c)
                  (let* ((arg (nth arg-i args))
                         (_ (when (bignump arg)
                              (signal 'error (list "Format specifier doesn’t match argument type"))))
                         (b (string arg)))
                    (setq arg-i (1+ arg-i))
                    (setq out (cons (nelisp--format-pad b width left-align zero-pad) out))))
                 ((or (eq conv ?f) (eq conv ?F)
                      (eq conv ?e) (eq conv ?E)
                      (eq conv ?g) (eq conv ?G))
                  (let* ((arg (nth arg-i args))
                         (x (nelisp--format-coerce-num arg))
                         (mag (if (< x 0) (- x) x))
                         (abs-body (nelisp--format-float-body
                                    conv (or precision 6) mag))
                         (b (cond
                             ((< x 0) (concat "-" abs-body))
                             (plus    (concat "+" abs-body))
                             (space   (concat " " abs-body))
                             (t       abs-body))))
                    (setq arg-i (1+ arg-i))
                    (setq out (cons (nelisp--format-pad b width left-align zero-pad) out))))
                 (t (signal 'error (list (concat "format: unsupported conversion %"
                                                  (string conv))))))))))))))
    (apply (function concat) (nreverse out))))

;; Rust-min (2026-05-06 batch 6c): leaf string/sequence builtins that
;; compose trivially over `concat' / `apply' / `vector' / `append'.
;; All 5 below were thin wrappers in `bi_*' with no Sexp-internal
;; logic — pure dispatch + char-codepoint validation.  The elisp
;; versions inherit the same validation by re-using `concat' (= the
;; Rust primitive that already rejects non-int-or-string args).
(defun string (&rest args)
  (concat args))

(defun char-to-string (ch)
  (string ch))

(defun string-to-char (s)
  (if (= (length s) 0) 0 (aref s 0)))

(defalias 'unibyte-string 'string)

(defun vconcat (&rest args)
  (apply (function vector)
         (apply (function append) (append args (list nil)))))

;; Rust-min (2026-05-06 batch 6b): substring as elisp.  Walks chars
;; via `aref' (= O(N) per access in the current Sexp::Str repr) and
;; rebuilds via `concat' of an int-list — same hot-loop pattern as
;; existing `regexp-quote' / `string-trim*' / `string-search'
;; migrations.  Vector substring stays in Rust because the elisp
;; path here is string-only by design (= scope-matched to the
;; previous `bi_substring' which only accepted strings).
(defun substring (seq from &optional to)
  "Return the SEQ slice [FROM, TO); vector support added (Doc 22 A5)."
  (if (vectorp seq)
      (let* ((len (length seq))
             (from (if (< from 0) (+ len from) from))
             (to (cond ((null to) len)
                       ((< to 0) (+ len to))
                       (t to))))
        (when (or (< from 0) (< to from) (> to len))
          (error "Args out of range"))
        (let ((out (make-vector (- to from) nil))
              (i 0))
          (while (< (+ from i) to)
            (aset out i (aref seq (+ from i)))
            (setq i (1+ i)))
          out))
    (let* ((len (length seq))
           (from (if (< from 0) (+ len from) from))
           (to (cond ((null to) len)
                     ((< to 0) (+ len to))
                     (t to))))
      (when (or (< from 0) (< to from) (> to len))
        (error "Args out of range"))
      (let ((chars nil) (i to))
        (while (> i from)
          (setq i (1- i))
          (setq chars (cons (aref seq i) chars)))
        (concat chars)))))

;; Rust-min (2026-05-06): compare-strings as elisp.  Emacs primitive
;; signature: (compare-strings STR1 START1 END1 STR2 START2 END2
;; &optional IGNORE-CASE).  Returns:
;;   t                       — STR1[start1..end1] equals STR2[start2..end2]
;;   positive integer (1+pos) — STR1 > STR2 at that 1-based offset
;;   negative integer        — STR1 < STR2 at that offset
;; nil starts default to 0; nil ends default to (length STR).
;; IGNORE-CASE non-nil upcases each char before comparing (matching
;; Emacs 31.1 src/fns.c Fcompare_strings, which upcases rather than
;; downcases).  Bounds/type checks mirror Fcompare_strings too: STR1
;; then STR2 (CHECK_STRING), STR1's START1/END1 pair validated in full
;; (`nelisp--compare-strings-subarray', below) before START2/END2 is
;; even looked at.  Kept in step with the standalone prelude's copy
;; (scripts/nelisp-stdlib-prelude.el), fixed there 2026-09-28 after
;; test/nelisp-string-equal-ignore-case-parity-test.el found the
;; downcase/no-bounds-check divergence from host Emacs.
(unless (fboundp 'nelisp--compare-strings-subarray)
  (defun nelisp--compare-strings-subarray (str start end size)
    "Validate START/END against SIZE the way Emacs's `validate_subarray' does.
Return (FROM . TO).  STR, START, and END are used only for the
`args-out-of-range' error data (Emacs 31.1 src/fns.c)."
    (let (from to)
      (cond
       ((integerp start) (setq from (if (< start 0) (+ start size) start)))
       ((null start) (setq from 0))
       (t (signal 'wrong-type-argument (list 'integerp start))))
      (cond
       ((integerp end) (setq to (if (< end 0) (+ end size) end)))
       ((null end) (setq to size))
       (t (signal 'wrong-type-argument (list 'integerp end))))
      (unless (and (<= 0 from) (<= from to) (<= to size))
        (signal 'args-out-of-range (list str start end)))
      (cons from to))))

;; The body lives in an ordinary function: `compare-strings' itself carries a
;; whole-function VM intrinsic that declines IGNORE-CASE and would then run the
;; body in the interpreter.
(defun nelisp--compare-strings-1 (str1 start1 end1 str2 start2 end2 &optional ignore-case)
  ;; Early IGNORE-CASE fast path, taken only for plain in-range bounds, so
  ;; every error case still reaches the validating body below unchanged.
  (let* ((early (and ignore-case (stringp str1) (stringp str2)
                     (fboundp 'nelisp--casify-fast) (fboundp 'current-case-table)
                     (let* ((len1 (length str1)) (len2 (length str2))
                            (a (or start1 0)) (c (or start2 0))
                            (b (or end1 len1)) (d (or end2 len2)))
                       (and (integerp a) (integerp b) (integerp c) (integerp d)
                            (progn (when (< len1 b) (setq b len1))
                                   (when (< len2 d) (setq d len2))
                                   (and (<= 0 a) (<= a b) (<= 0 c) (<= c d)))
                            (list a b c d)))))
         (tbl (and early (current-case-table)))
         (u1 (and tbl (nelisp--casify-fast str1 1 tbl)))
         (u2 (and (stringp u1) (nelisp--casify-fast str2 1 tbl))))
    (if (stringp u2)
        (compare-strings u1 (car early) (car (cdr early)) u2
                         (car (cdr (cdr early))) (car (cdr (cdr (cdr early)))) nil)
  (nelisp--check-string str1)
  (nelisp--check-string str2)
  (let ((len1 (length str1))
        (len2 (length str2)))
    ;; Backward compatibility: silently bring a too-large positive END
    ;; into range (mirrors the check in Fcompare_strings before it
    ;; calls validate_subarray).
    (when (and (integerp end1) (< len1 end1)) (setq end1 len1))
    (when (and (integerp end2) (< len2 end2)) (setq end2 len2))
    (let* ((range1 (nelisp--compare-strings-subarray str1 start1 end1 len1))
           (a (car range1))
           (b (cdr range1))
           (range2 (nelisp--compare-strings-subarray str2 start2 end2 len2))
           (c (car range2))
           (d (cdr range2))
           (n1 (- b a))
           (n2 (- d c))
           (n (if (< n1 n2) n1 n2))
           (raw1 (and (not (multibyte-string-p str1)) (multibyte-string-p str2)))
           (raw2 (and (not (multibyte-string-p str2)) (multibyte-string-p str1)))
           ;; IGNORE-CASE fast path: upcase both whole strings once.  The
           ;; native answer is exact only for ASCII-only strings (lengths
           ;; unchanged, so the indices below stay valid); otherwise nil
           ;; and the per-character loop runs as before.
           (fast (and ignore-case
                      (fboundp 'nelisp--casify-fast)
                      (fboundp 'current-case-table)
                      (let* ((tbl (current-case-table))
                             (u1 (nelisp--casify-fast str1 1 tbl))
                             (u2 (and (stringp u1)
                                      (nelisp--casify-fast str2 1 tbl))))
                        (and (stringp u2) (cons u1 u2)))))
           (s1 (if fast (car fast) str1))
           (s2 (if fast (cdr fast) str2))
           (i 0)
           (result t))
      (while (and (not fast) (< i n) (eq result t))
        (let* ((ch1 (aref s1 (+ a i)))
               (ch2 (aref s2 (+ c i)))
               (ch1 (if (and raw1 (>= ch1 128)) (+ ch1 4194048) ch1))
               (ch2 (if (and raw2 (>= ch2 128)) (+ ch2 4194048) ch2))
               (k1 (if (and ignore-case (not fast)) (upcase ch1) ch1))
               (k2 (if (and ignore-case (not fast))
                       (if (eq ch1 ch2) k1 (upcase ch2))
                     ch2)))
          (cond
           ((< k1 k2) (setq result (- (1+ i))))
           ((> k1 k2) (setq result (1+ i)))
           (t (setq i (1+ i))))))
      (cond
       ;; Both ranges are validated and the upcased copies have the same
       ;; lengths, so the case-sensitive native comparison gives the answer.
       (fast (compare-strings (car fast) a b (cdr fast) c d nil))
       ((not (eq result t)) result)
       ((= n1 n2) t)
       ((< n1 n2) (- (1+ n)))
       (t (1+ n))))))))

(defun compare-strings (str1 start1 end1 str2 start2 end2 &optional ignore-case)
  (nelisp--compare-strings-1 str1 start1 end1 str2 start2 end2 ignore-case))

;; Rust-min (2026-05-06): regexp-quote — pure char-by-char escape of
;; the GNU Emacs regex meta-charset.  Migrated from build-tool/src/
;; eval/builtins.rs `bi_regexp_quote'.
(defun regexp-quote (s)
  ;; Emacs escapes exactly these eight: $ * + . ? [ \\ ^ -- the characters
  ;; that ARE special in its regexp syntax.  This escaped six more, and five
  ;; of them made things worse rather than merely noisier: in Emacs regexps
  ;; ( ) { } | are LITERAL, and the constructs are the backslashed forms, so
  ;; escaping a literal `(' turns it into a group opener.  `(regexp-quote
  ;; "(a)")' produced "\\(a\\)", which is a capturing group matching "a" --
  ;; the opposite of quoting.  Same for | becoming alternation and {} becoming
  ;; a repetition count.  The sixth, ], Emacs leaves alone; \\] is harmless but
  ;; is not what Emacs returns, so a caller comparing quoted strings misses.
  ;; Measured 2026-08-19 against Emacs 30.1 over all 128 ASCII codes.
  (let ((out nil)
        (i 0)
        (n (length s)))
    (while (< i n)
      (let ((ch (aref s i)))
        (when (or (eq ch ?.) (eq ch ?*) (eq ch ?+) (eq ch ??)
                  (eq ch ?\[) (eq ch ?^) (eq ch ?$) (eq ch ?\\))
          (setq out (cons ?\\ out)))
        (setq out (cons ch out)))
      (setq i (1+ i)))
    (concat (nreverse out))))

;; Rust-min (2026-05-06): file-name-* — pure path string slicing.
;; Migrated from build-tool/src/eval/builtins.rs `bi_file_name_*'.

;; Byte-identical to the prelude copy so `make ns-gate' polices the two.
(unless (fboundp 'nelisp--check-string)
  (defun nelisp--check-string (x)
    (unless (stringp x) (signal 'wrong-type-argument (list 'stringp x)))
    x))

(defun file-name-directory (path)
  "Return the directory part of PATH, or nil if PATH has no slash.
Result keeps the trailing slash."
  (nelisp--check-string path)
  (let ((idx -1)
        (i 0)
        (n (length path)))
    (while (< i n)
      (when (eq (aref path i) ?/)
        (setq idx i))
      (setq i (1+ i)))
    (if (< idx 0)
        nil
      (substring path 0 (1+ idx)))))

(defun file-name-nondirectory (path)
  (nelisp--check-string path)
  (let ((idx -1) (i 0) (n (length path)))
    (while (< i n) (when (eq (aref path i) ?/) (setq idx i)) (setq i (1+ i)))
    (if (< idx 0) path (substring path (1+ idx)))))

(defun file-name-as-directory (path)
  "Return PATH with a trailing `/' appended if not already present."
  (nelisp--check-string path)
  (cond
   ((= (length path) 0) "./")
   ((eq (aref path (1- (length path))) ?/) path)
   (t (concat path "/"))))
;; Emacs strips the whole run of trailing slashes, not one of them:
;; "a//" is "a".  Stripping exactly one left "a/", which still names a
;; directory and so defeats the point of calling this at all.  A name that
;; is nothing but slashes keeps one, matching Emacs on "/" and "///".
(defun directory-file-name (path)
  (nelisp--check-string path)
  (let* ((n (length path))
         ;; A Win32 drive root is still a root after its redundant trailing
         ;; separators are removed.  Keep exactly the slash after the colon.
         (root-length
          (and (eq system-type 'windows-nt)
               (>= n 3)
               (or (<= ?A (aref path 0) ?Z)
                   (<= ?a (aref path 0) ?z))
               (eq (aref path 1) ?:)
               (eq (aref path 2) ?/)
               3)))
    (while (if (> n (or root-length 1)) (eq (aref path (1- n)) ?/) nil)
      (setq n (1- n)))
    (if (= n (length path)) path (substring path 0 n))))
;; Rust-min batch 7d (2026-05-07, Doc 50 stage 2): `expand-file-name'
;; and `file-truename' migrated from Rust to elisp.  expand-file-name
;; is pure path arithmetic + a `default-directory' lookup; it needs
;; ZERO new primitives (= file-name-as-directory + concat + aref are
;; all elisp-side).  file-truename adds 1 syscall primitive
;; (`nelisp--syscall-canonicalize' = std::fs::canonicalize wrapper)
;; for the symlink-resolve sliver, with elisp fall-back-on-error
;; matching the prior Rust `unwrap_or(full)' behaviour.
;;
;; The Rust impl had a `current_dir()' fallback for the case where
;; both BASE arg and `default-directory' were nil; NeLisp always
;; sets `default-directory' at startup so that fallback never fired
;; in practice and is dropped here.
(defun string-lessp (str1 str2)
  "Return t if STR1 sorts before STR2 lexicographically by codepoint."
  ;; Ordering does not promote mixed unibyte characters to byte8, unlike
  ;; compare-strings. Keep the same reference algorithm as the prelude.
  (unless (or (stringp str1) (symbolp str1))
    (signal 'wrong-type-argument (list 'stringp str1)))
  (unless (or (stringp str2) (symbolp str2))
    (signal 'wrong-type-argument (list 'stringp str2)))
  (let* ((sa (if (symbolp str1) (symbol-name str1) str1))
         (sb (if (symbolp str2) (symbol-name str2) str2))
         (la (length sa)) (lb (length sb)) (i 0) (result nil) (done nil))
    (while (and (not done) (< i la) (< i lb))
      (let ((ca (aref sa i)) (cb (aref sb i)))
        (cond ((< ca cb) (setq result t done t))
              ((> ca cb) (setq result nil done t))))
      (setq i (1+ i)))
    (if done result (< la lb))))

;; Rust-min batch 7c (2026-05-07, Doc 50 stage 2): `file-name-extension'
;; was a pure-string slicer in `bi_file_name_extension' — `rsplit('/')'
;; for the basename + `rsplit_once('.')' for the extension.  No syscall,
;; so migrating to elisp needs ZERO new primitives (= cheaper than
;; even batch 7b).  The PERIOD optional arg in host emacs (= include
;; the leading `.') is also accepted+ignored here because the prior
;; Rust impl ignored args[1] as well.
(defun file-name-extension (path &optional period)
  "Return PATH's extension after the last period.
Return nil when PATH has no period or its basename starts with one.  With
PERIOD non-nil, include the period and return the empty string if absent."
  (let* ((file (file-name-nondirectory path))
         (n (length file))
         (default-version-regexp
          "\\(?:~\\|\\.~[-[:alnum:]:#@^._]+\\(?:~[[:digit:]]+\\)?~\\)"))
    ;; Keep handlers and custom version rules on the general path.  With
    ;; GNU's default regexp, a version suffix always ends in ~.
    (let* ((versioned (or file-name-handler-alist
                          (and (boundp 'file-name-version-regexp)
                               (not (equal file-name-version-regexp
                                           default-version-regexp)))
                          (and (> n 0) (eq (aref file (1- n)) ?~))))
           (scan-with-regexp (or versioned (> n 32)))
           (idx -1))
      (if scan-with-regexp
          (save-match-data
            (when versioned
              (setq file (file-name-sans-versions file)
                    n (length file)))
            (if (> n 32)
                (setq idx (or (string-match "\\.[^.]*\\'" file) -1))
              (let ((i 0))
                (while (< i n)
                  (when (eq (aref file i) ?.) (setq idx i))
                  (setq i (1+ i)))))
            (cond
             ((< idx 0) (if period "" nil))
             ((= idx 0) (if period "" nil))
             (t (substring file (+ idx (if period 0 1))))))
        (let ((i 0))
          (while (< i n)
            (when (eq (aref file i) ?.) (setq idx i))
            (setq i (1+ i)))
          (cond
           ((< idx 0) (if period "" nil))
           ((= idx 0) (if period "" nil))
           (t (substring file (+ idx (if period 0 1))))))))))

;; Rust-min (2026-05-06): shared whitespace predicate for string splitting
;; and numeric parsing; the trim and prefix/suffix helpers come from GNU.

(defun nelisp-stdlib--whitespace-p (ch)
  "Return non-nil when CH (= integer codepoint) is ASCII whitespace.
Shared by string splitting and numeric parsing."
  (or (eq ch ?\s) (eq ch ?\t) (eq ch ?\n) (eq ch ?\r)
      (eq ch ?\f) (eq ch 11)))                ; 11 = ?\v

(defun string-search (needle haystack &optional start)
  (unless (stringp needle)
    (signal 'wrong-type-argument (list 'stringp needle)))
  (unless (stringp haystack)
    (signal 'wrong-type-argument (list 'stringp haystack)))
  (let ((haystack-length (length haystack)))
    (when start
      (unless (integerp start)
        (signal 'wrong-type-argument (list 'fixnump start)))
      (when (or (< start 0) (> start haystack-length))
        (signal 'args-out-of-range (list start))))
    (let* ((start (or start 0))
           (native-result
            (if (fboundp 'nelisp--string-search-chars)
                (nelisp--string-search-chars needle haystack start)
              t))
           (needle-multibyte (multibyte-string-p needle))
           (scan-needed
            (or (memq native-result '(nil t))
                (and needle-multibyte
                     (> (string-bytes needle) (length needle)))) )
           (byte8-needle
            (and scan-needed
                 (let ((i 0) found)
                   (while (and (< i (length needle)) (not found))
                     (let ((character (aref needle i)))
                       (setq found
                             (or (and (>= character 128) (<= character 255))
                                 (>= character #x3fff80))))
                     (setq i (1+ i)))
                   found)))
           (fallback (or (eq native-result t) byte8-needle))
           (needle (if (and byte8-needle (not needle-multibyte))
                       (string-to-multibyte needle)
                     needle))
           (haystack (if (and byte8-needle
                              (not (multibyte-string-p haystack)))
                         (string-to-multibyte haystack)
                       haystack))
           (needle-length (length needle))
           (haystack-length (length haystack)))
      (if (not fallback)
          native-result
        (cond
         ((= needle-length 0) start)
         ((> needle-length haystack-length) nil)
         (t
          (let ((i start)
                (found nil)
                (limit (- haystack-length needle-length)))
            (while (and (not found) (<= i limit))
              (let ((j 0)
                    (match t))
                (while (and match (< j needle-length))
                  (if (eq (aref needle j) (aref haystack (+ i j)))
                      (setq j (1+ j))
                    (setq match nil)))
                (if match
                    (setq found i)
                  (setq i (1+ i)))))
            found)))))))

;; Rust-min batch 6n (2026-05-06): `string-equal' migrated from Rust
;; to elisp.  The previous `bi_string_eq' was a 4-line wrapper:
;;   (1) coerce both args via `string_value' (= Str/MutStr → string,
;;       Symbol → name, Nil → "nil", T → "t", else wrong-type)
;;   (2) `==' compare the two strings
;; All steps are pure elisp once we have `symbol-name' (= Rust
;; primitive that already coerces nil/t to "nil"/"t") and `equal'
;; (= structural compare, which on two strings reduces to char-by-
;; char).  The defalias `string=' → `string-equal' from batch 6e
;; (lisp/nelisp-stdlib-misc.el) survives unchanged.
(defun string-equal (a b)
  (let ((sa (cond ((stringp a) a)
                  ((symbolp a) (symbol-name a))
                  (t (signal 'wrong-type-argument (list 'stringp a)))))
        (sb (cond ((stringp b) b)
                  ((symbolp b) (symbol-name b))
                  (t (signal 'wrong-type-argument (list 'stringp b))))))
    (equal sa sb)))
(defun nelisp--split-on-literal (s sep)
  "Split S on each non-overlapping literal occurrence of SEP.
Returns a list of strings.  SEP must be non-empty."
  (let ((acc nil)
        (start 0)
        (slen (length s))
        (seplen (length sep))
        (continue t))
    (while continue
      (let ((idx (string-search sep s start)))
        (cond
         (idx
          (setq acc (cons (substring s start idx) acc))
          (setq start (+ idx seplen)))
         (t
          (setq acc (cons (substring s start slen) acc))
          (setq continue nil)))))
    (nreverse acc)))

(defun nelisp--split-on-whitespace (s)
  "Split S on runs of whitespace; drop leading/trailing empties.
Matches the Rust `str::split_whitespace' contract."
  (let ((acc nil)
        (i 0)
        (n (length s)))
    (while (< i n)
      (while (and (< i n) (nelisp-stdlib--whitespace-p (aref s i)))
        (setq i (1+ i)))
      (let ((start i))
        (while (and (< i n) (not (nelisp-stdlib--whitespace-p (aref s i))))
          (setq i (1+ i)))
        (when (> i start)
          (setq acc (cons (substring s start i) acc)))))
    (nreverse acc)))

(defun split-string (s &optional separators _omit-nulls _trim)
  (cond
   ((not (stringp s))
    (signal 'wrong-type-argument (list 'stringp s)))
   ((and (stringp separators) (> (length separators) 0))
    (nelisp--split-on-literal s separators))
   (t
    (nelisp--split-on-whitespace s))))

;; Rust-min batch 6p (2026-05-06): `upcase' / `downcase' / `capitalize'
;; migrated from Rust to elisp.  The previous Rust impls used
;; `char::to_uppercase' / `to_lowercase' / `is_alphabetic' (= full
;; Unicode case mapping), but NeLisp strings are stored byte-as-char
;; (= each UTF-8 byte becomes its own Latin-1 codepoint), so
;; "Unicode case mapping" was already broken for multi-byte input —
;; only ASCII case mapping was meaningful.  The elisp versions below
;; restrict to ASCII explicitly, which is functionally identical to
;; the previous Rust behaviour on the inputs callers actually pass.
;; Non-ASCII bytes pass through unchanged.

(defun nelisp--ascii-upcase-char (ch)
  "Return the ASCII upper-case form of CH (= int char), or CH itself
when CH is not an ASCII letter."
  (if (and (>= ch ?a) (<= ch ?z)) (- ch 32) ch))

(defun nelisp--ascii-downcase-char (ch)
  "Return the ASCII lower-case form of CH (= int char), or CH itself
when CH is not an ASCII letter."
  (if (and (>= ch ?A) (<= ch ?Z)) (+ ch 32) ch))

(defun nelisp--ascii-letter-p (ch)
  "Return non-nil when CH is an ASCII letter (A–Z or a–z)."
  (or (and (>= ch ?A) (<= ch ?Z))
      (and (>= ch ?a) (<= ch ?z))))

(defun nelisp--map-string (s fn)
  "Apply FN to each char of S, return the resulting string."
  (let ((out nil)
        (i 0)
        (n (length s)))
    (while (< i n)
      (setq out (cons (funcall fn (aref s i)) out))
      (setq i (1+ i)))
    (concat (nreverse out))))

;; Adapt GNU casefiddle.c's prepared context and per-character action.  The
;; downcase table and its upcase extra slot are the buffer's simple maps;
;; generated Unicode facts supply the separate full and titlecase mappings.
(defun nelisp--case-prepare-table ()
  "Return the current simple case table, deriving invalidated extras."
  (when (fboundp 'current-case-table)
    (let ((table (current-case-table)))
      (when (and table
                 (null (if (and (not (fboundp 'emacs-char-table-p))
                                (eq (symbol-function 'char-table-extra-slot)
                                    nelisp-casetab--native-extra))
                           ;; No sparse adapter and the native reader is in
                           ;; place: skip the generic accessor's checks.
                           (char-table-extra-slot table 1)
                         (nelisp-casetab--get-extra-slot table 1))))
        (set-case-table table))
      table)))

(defun nelisp--case-simple-character (character action table)
  "Case CHARACTER with prepared TABLE and simple ACTION."
  (let* ((upper (not (eq action 'lower)))
         (mapping (and table (if upper (nelisp-casetab--get-extra-slot table 0) table)))
         (value (or (and (eq action 'title)
                         (fboundp 'nelisp-unicode-titlecase-property)
                         (nelisp-unicode-titlecase-property character))
                    (and mapping (nelisp-casetab--ref mapping character)))))
    (cond ((and (integerp value) (>= value 0)) value)
          (table character)
          ((and upper (fboundp 'nelisp-unicode-simple-upcase))
           (nelisp-unicode-simple-upcase character))
          ((and (not upper) (fboundp 'nelisp-unicode-simple-downcase))
           (nelisp-unicode-simple-downcase character))
          (upper (if (and (<= ?a character) (<= character ?z))
                     (- character 32) character))
          (t (if (and (<= ?A character) (<= character ?Z))
                 (+ character 32) character)))))

(defun nelisp--case-word-character-p (character)
  "Return whether CHARACTER continues a casing word in the current syntax."
  (let ((syntax (if (fboundp 'char-syntax) (char-syntax character)
                  (if (or (and (<= ?0 character) (<= character ?9))
                          (and (<= ?A character) (<= character ?Z))
                          (and (<= ?a character) (<= character ?z))
                          (>= character 128)) ?w ?_))))
    (or (eq syntax ?w)
        (and (boundp 'case-symbols-as-words) case-symbols-as-words
             (eq syntax ?_)))))

(defun nelisp--case-character-piece (character action table full)
  "Return CHARACTER's case mapping for ACTION as a string.
FULL permits the one-to-many Unicode mappings used by multibyte strings."
  (let* ((simple (nelisp--case-simple-character character action table))
         (special (cond ((eq action 'lower)
                         (and full (boundp 'nelisp--unicode-full-downcase)
                              nelisp--unicode-full-downcase))
                        ((eq action 'title)
                         (and (boundp 'nelisp--unicode-full-titlecase)
                              nelisp--unicode-full-titlecase))
                        (t (and full (boundp 'nelisp--unicode-full-upcase)
                                nelisp--unicode-full-upcase))))
         (piece (if (and special (fboundp 'nelisp--unicode-full-map))
                    (nelisp--unicode-full-map special character simple)
                  (char-to-string simple))))
    ;; Single characters can use a simple titlecase property, but cannot
    ;; expand through a special titlecase string (case_single_character).
    (if (and (not full) (/= (length piece) 1))
        (char-to-string simple) piece)))

(defun nelisp--case-byte (byte mapped action)
  "Constrain MAPPED to a byte, using GNU's ASCII fallback for BYTE."
  (if (and (< byte 128) (>= mapped 256))
      (if (eq action 'lower)
          (if (and (<= ?A byte) (<= byte ?Z)) (+ byte 32) byte)
        (if (and (<= ?a byte) (<= byte ?z)) (- byte 32) byte))
    (logand mapped 255)))

(defun nelisp--case-multibyte-p ()
  "Return the current buffer's multibyte flag for case operations."
  (if (fboundp 'nelisp--buffer-multibyte-p)
      (nelisp--buffer-multibyte-p (current-buffer))
    (or (not (boundp 'enable-multibyte-characters))
        enable-multibyte-characters)))

(defun nelisp--case-object (object action)
  "Case character or string OBJECT with the current buffer's case table.
ACTION is `upper', `lower', `capitalize', or `initials'."
  (let ((table (nelisp--case-prepare-table)))
    (cond
     ((and (integerp object) (>= object 0) (fixnump object))
      ;; do_casify_natnum preserves modifier flags and noncharacters.
      (if (> object #xfc00000) object
        (let* ((flags (logand object #xfc00000))
               (character (logand object #x3fffff))
               (unibyte (and (< character 256) (not (nelisp--case-multibyte-p))))
               (key (if (and unibyte (>= character 128))
                        (+ character #x3fff00) character))
               (mode (if (memq action '(capitalize initials)) 'title action))
               (mapped (aref (nelisp--case-character-piece key mode table nil) 0)))
          (logior flags (if unibyte (logand mapped 255) mapped)))))
     ((not (stringp object))
      (signal 'wrong-type-argument (list 'char-or-string-p object)))
     ((= (length object) 0) object)
     (t
      (let ((unibyte (unibyte-string-p object))
            (i 0) (n (length object)) (inword nil) parts)
        (while (< i n)
          (let* ((byte (aref object i))
                 (character (if (and unibyte (>= byte 128))
                                (+ byte #x3fff00) byte))
                 (word (nelisp--case-word-character-p character))
                 (mode (cond ((eq action 'capitalize) (if inword 'lower 'title))
                             ((eq action 'initials) (and (not inword) 'title))
                             (t action)))
                 (piece (if mode
                            (nelisp--case-character-piece character mode table
                                                          (not unibyte))
                          (char-to-string character))))
            ;; GNU applies final sigma after ordinary mapping, based on the
            ;; immediately preceding and following word-syntax characters.
            (when (and (not unibyte) inword (= character #x3a3)
                       (not (equal piece (char-to-string character)))
                       (or (= (1+ i) n)
                           (not (nelisp--case-word-character-p
                                 (aref object (1+ i))))))
              (setq piece "ς"))
            (push (if unibyte
                      (nelisp--case-byte byte (aref piece 0) mode)
                    piece) parts)
            (setq inword word i (1+ i))))
        (if unibyte
            (let ((result (apply #'unibyte-string (nreverse parts))) (position 0))
              ;; GNU copies the unibyte input, including its properties.
              (while (< position n)
                (let ((end (or (next-property-change position object) n)))
                  (set-text-properties position end
                                       (text-properties-at position object) result)
                  (setq position end)))
              result)
          (string-make-multibyte (apply #'concat (nreverse parts)))))))))

(defun upcase (object)
  "Convert character or string OBJECT to uppercase using the current case table."
  (nelisp--case-object object 'upper))

(defun downcase (object)
  "Convert character or string OBJECT to lowercase using the current case table."
  (nelisp--case-object object 'lower))

(defun capitalize (object)
  "Capitalize each word of OBJECT using the current case and syntax tables."
  (nelisp--case-object object 'capitalize))

(defun upcase-initials (object)
  "Uppercase each word initial of OBJECT, preserving the rest of each word."
  (nelisp--case-object object 'initials))

(defun char-equal (a b)
  "Return whether characters A and B match with the current case-fold setting."
  (unless (characterp a)
    (signal 'wrong-type-argument (list 'characterp a)))
  (unless (characterp b)
    (signal 'wrong-type-argument (list 'characterp b)))
  (or (= a b)
      (and case-fold-search
           (let ((table (and (fboundp 'current-case-table) (current-case-table)))
                 (unibyte (not (nelisp--case-multibyte-p))))
             ;; editfns.c compares downcase-table values before converting
             ;; back to bytes; numeric downcase would truncate those values.
             (= (nelisp--case-simple-character
                 (if (and unibyte (>= a 128) (< a 256)) (+ a #x3fff00) a)
                 'lower table)
                (nelisp--case-simple-character
                 (if (and unibyte (>= b 128) (< b 256)) (+ b #x3fff00) b)
                 'lower table))))))

;; Rust-min (2026-05-06 batch 5b): bool-vector / char-table.
;;
;; bool-vector: prior Rust impl had a dedicated `Sexp::BoolVector'
;; variant backing.  The user-facing surface (`bool-vector-p',
;; constructors) is migrated to plain elisp using regular vectors
;; with t/nil entries.  The internal Rust variant is kept ALIVE
;; only for image-format backward-compat (= legacy v2 images
;; carrying TAG_BOOL_VECTOR still decode); the elisp surface no
;; longer creates new instances of it, so practical usage routes
;; entirely through `Sexp::Vector'.
;;
;; char-table: was unused throughout NeLisp's lisp/ + test/ corpus
;; and in nelisp-emacs's elisp side.  The Rust dispatch +
;; implementations were retired wholesale.  When a future caller
;; needs char-table semantics, it can be added back as an elisp
;; tagged-plist representation; until then the symbols are
;; void-function so callers fail fast instead of silently no-op.

(defun make-bool-vector (length init)
    (unless (and (integerp length) (>= length 0))
      (signal 'wrong-type-argument (list 'wholenump length)))
    (make-vector length (and init t)))

(defun bool-vector (&rest args)
    "Bool vectors are plain vectors of t/nil in this runtime (Doc 22)."
    (apply #'vector (mapcar (lambda (x) (and x t)) args)))

(defun bool-vector-p (_x)
    "Always nil: bool vectors are plain vectors here (Doc 22)."
    nil)

;; Rust-min (2026-05-06 batch 5a): string-to-number — pure-elisp parse
;; (= no new Rust primitives required, since NeLisp's mixed-mode
;; arithmetic already promotes int op float → float).

(defun nelisp-stdlib--digit-value (ch radix)
  "Return integer 0..RADIX-1 encoded by CH, or nil if CH is not a digit
in the given RADIX (= 2..36).  Accepts both upper- and lowercase
letters for RADIX > 10."
  (let ((v (cond
            ((and (>= ch ?0) (<= ch ?9)) (- ch ?0))
            ((and (>= ch ?a) (<= ch ?z)) (+ 10 (- ch ?a)))
            ((and (>= ch ?A) (<= ch ?Z)) (+ 10 (- ch ?A)))
            (t nil))))
    (if (and v (< v radix)) v nil)))

(defun string-to-number (s &optional radix)
  "Parse a number from the leading portion of S.
RADIX (default 10) selects the integer base.  Float syntax (`.',
`e' / `E') is recognised only when RADIX is 10 or nil — otherwise
only the integer prefix is accepted (matching the host Emacs
contract).  Returns 0 when no leading digit is found.

Pure-elisp impl: int parse drives a digit loop; float branch uses
`(/ frac 1.0 ...)' for promote-on-mixed semantics and a multiply
loop for the exponent (= no `expt' / `float' primitive needed)."
  (let* ((r (or radix 10))
         (n (length s))
         (i 0))
    ;; Skip leading whitespace.
    (while (and (< i n) (nelisp-stdlib--whitespace-p (aref s i)))
      (setq i (1+ i)))
    (let ((sign 1))
      (cond
       ((and (< i n) (eq (aref s i) ?-))
        (setq sign -1)
        (setq i (1+ i)))
       ((and (< i n) (eq (aref s i) ?+))
        (setq i (1+ i))))
      (let ((int-part 0)
            (int-digits 0))
        ;; Integer-digit loop.
        (let ((continue t))
          (while (and continue (< i n))
            (let ((d (nelisp-stdlib--digit-value (aref s i) r)))
              (cond
               (d
                (setq int-part (+ (* int-part r) d))
                (setq i (1+ i))
                (setq int-digits (1+ int-digits)))
               (t (setq continue nil))))))
        (cond
         ;; Float branch (only when radix = 10 and we hit `.' / `e' / `E').
         ((and (= r 10)
               (< i n)
               (or (eq (aref s i) ?.)
                   (eq (aref s i) ?e)
                   (eq (aref s i) ?E)))
          (let ((frac-num 0)
                (frac-denom 1)
                (frac-digits 0)
                (exp-sign 1)
                (exp-val 0)
                (has-exp nil))
            ;; Optional fractional part.
            (when (and (< i n) (eq (aref s i) ?.))
              (setq i (1+ i))
              (let ((continue t))
                (while (and continue (< i n))
                  (let ((d (nelisp-stdlib--digit-value (aref s i) 10)))
                    (cond
                     (d
                      (setq frac-num (+ (* frac-num 10) d))
                      (setq frac-denom (* frac-denom 10))
                      (setq frac-digits (1+ frac-digits))
                      (setq i (1+ i)))
                     (t (setq continue nil)))))))
            ;; Optional exponent.
            (when (and (< i n)
                       (or (eq (aref s i) ?e) (eq (aref s i) ?E)))
              (setq i (1+ i))
              (cond
               ((and (< i n) (eq (aref s i) ?-))
                (setq exp-sign -1)
                (setq i (1+ i)))
               ((and (< i n) (eq (aref s i) ?+))
                (setq i (1+ i))))
              (let ((continue t))
                (while (and continue (< i n))
                  (let ((d (nelisp-stdlib--digit-value (aref s i) 10)))
                    (cond
                     (d
                      (setq exp-val (+ (* exp-val 10) d))
                      (setq i (1+ i))
                      (setq has-exp t))
                     (t (setq continue nil)))))))
            ;; Compute value: (sign * (int-part + frac-num/frac-denom)) * 10^exp.
            ;; A trailing `.' with nothing after it does NOT make a float:
            ;; Emacs reads "1." as the integer 1 and "-2." as -2.  Entering
            ;; the float branch on the `.' alone returned 1.0, which is a
            ;; different type flowing into whatever the caller does next.
            (if (and (= frac-digits 0) (not has-exp))
                (* sign int-part)
            (let* ((mag (+ int-part (/ frac-num (* frac-denom 1.0))))
                   (val (* sign mag)))
              (when has-exp
                (let ((mul (if (>= exp-sign 0) 10.0 0.1))
                      (k exp-val))
                  (while (> k 0)
                    (setq val (* val mul))
                    (setq k (1- k)))))
              val))))
         ;; Pure integer.
         ((> int-digits 0) (* sign int-part))
         (t 0))))))

(defun nelisp-stdlib--sort-merge (a b pred)
  "Stable merge of two sorted lists A and B under PRED."
  (let ((acc nil))
    (while (and a b)
      (let ((less (funcall pred (car a) (car b))))
        (when (and (boundp 'quit-flag) quit-flag (not (bound-and-true-p inhibit-quit)))
          (signal 'quit nil))
        (if less
            (setq acc (cons (car a) acc)
                  a (cdr a))
          (setq acc (cons (car b) acc)
                b (cdr b)))))
    (while a (setq acc (cons (car a) acc)) (setq a (cdr a)))
    (while b (setq acc (cons (car b) acc)) (setq b (cdr b)))
    (nreverse acc)))

(defun nelisp-stdlib--sort-split (list)
  "Split LIST into two roughly equal halves; return (FIRST . SECOND)."
  (let ((slow list)
        (fast (cdr list)))
    (while (and fast (cdr fast))
      (setq slow (cdr slow))
      (setq fast (cdr (cdr fast))))
    (let ((second (cdr slow)))
      (setcdr slow nil)
      (cons list second))))

(defun nelisp-stdlib--sort-list (list pred)
  "Recursive merge-sort of LIST under PRED.  Mutates LIST's spine via
`setcdr' inside `--sort-split'; callers should ensure LIST is owned."
  (cond
   ((null list) nil)
   ((null (cdr list)) list)
   (t
    (let ((halves (nelisp-stdlib--sort-split list)))
      (nelisp-stdlib--sort-merge
       (nelisp-stdlib--sort-list (car halves) pred)
       (nelisp-stdlib--sort-list (cdr halves) pred)
       pred)))))

(defun sort (seq pred)
  "Sort SEQ (= list or vector) by PRED.  Returns the sorted sequence
of the same shape as SEQ.  Stable for equal elements (= merge sort).

Note: in host Emacs `sort' destructively rearranges LIST; here we
use `setcdr' in the merge-split helper, so the caller's list spine
may be modified.  Callers depending on input identity should
`copy-sequence' first."
  (cond
   ((null seq) nil)
   ((consp seq)
    ;; Copy the spine first so the input list's identity is preserved.
    (let ((work (copy-sequence seq)))
      (nelisp-stdlib--sort-list work pred)))
   ((vectorp seq)
    (let* ((n (length seq))
           (lst nil)
           (i (1- n)))
      (while (>= i 0)
        (setq lst (cons (aref seq i) lst))
        (setq i (1- i)))
      (let* ((sorted (nelisp-stdlib--sort-list lst pred))
             (out (make-vector n nil))
             (j 0)
             (cur sorted))
        (while cur
          (aset out j (car cur))
          (setq j (1+ j))
          (setq cur (cdr cur)))
        out)))
   (t
    (signal 'wrong-type-argument (list 'sequencep seq)))))

;; Kept byte-for-byte in step with the copy in
;; scripts/nelisp-stdlib-prelude.el, which is the one baked into the
;; standalone.  `make ns-gate' reports these as an ns-collision-divergent
;; the moment they differ, and it did: fixing only the prelude produced
;; exactly the drift that made this file's `split-string' and `sort' stale
;; enough to send a review chasing code nothing runs.
(defun mapconcat (fn seq &optional sep)
  (let* ((items (if (if (null seq) 1 (consp seq)) seq (append seq nil)))
         (out "")
         (first t)
         (joiner (or sep ""))
         (tail items))
    (while tail
      (unless first
        (setq out (concat out joiner)))
      (setq out (concat out (funcall fn (car tail))))
      (setq first nil)
      (setq tail (cdr tail)))
    out))

;;;; --- Doc 87 §86.1.f Tier 2 wrappers: nl-downcase / nl-upcase ----
;;;; --- nl-split-by-non-alnum --------------------------------------

;; Doc 87 §86.1.f Tier 2 wrappers — UTF-8 case + alnum-tokenize via
;; the `nl_jit_downcase' / `nl_jit_upcase' / `nl_jit_split_by_non_alnum'
;; trampolines in `build-tool/src/jit/strings.rs'.  Replace the
;; deleted `bi_nl_downcase' / `bi_nl_upcase' / `bi_nl_split_by_non_alnum'
;; helpers in `eval/builtins.rs'.

(fset 'nl-downcase
      (lambda (s)
        (condition-case _err
            (nl-jit-call-out-1 "nl_jit_downcase" s)
          (error
           (nelisp--signal-wrong-type 'stringp s)))))

(fset 'nl-upcase
      (lambda (s)
        (condition-case _err
            (nl-jit-call-out-1 "nl_jit_upcase" s)
          (error
           (nelisp--signal-wrong-type 'stringp s)))))

;; The Rust trampoline reads OMIT-EMPTY = `!Nil' (= true unless the
;; second arg is the symbol `nil').  Original `bi_*' contract: when
;; the 2nd arg is omitted the default is `true' (= drop empties); the
;; user has to pass an explicit `nil' to retain empty fragments.  We
;; mirror this via `(2-arity)' detection — if the caller passes 1
;; arg, send `t'; if they pass 2 args, send whatever they passed.
;; The AOT-compiled `nl_jit_split_by_non_alnum' body builds the
;; result cons list in REVERSE order (prepend-each-part algorithm).
;; `nreverse' restores forward order matching the former Rust contract.
(fset 'nl-split-by-non-alnum
      (lambda (s &rest rest)
        (condition-case _err
            (nreverse
             (nl-jit-call-out-2
              "nl_jit_split_by_non_alnum" s
              (if (null rest) t (car rest))))
          (error
           (nelisp--signal-wrong-type 'stringp s)))))

;; nelisp-stdlib-plist-str.el ends here
