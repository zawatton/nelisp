;;; nelisp-cc-reader-parser.el --- Doc 116 §116.B pure-elisp Reader parser  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This file is not part of GNU Emacs.

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Doc 116 §116.B — pure-elisp AOT implementation of the
;; recursive-descent s-expression parser in
;; `build-tool/src/reader/parser.rs' (~485 LOC Rust → ~500 LOC elisp).
;; Consumes the Token stream emitted by §116.A's
;; `nelisp_reader_lex_one' and produces final `Sexp' values via the
;; existing AOT grammar primitives (cons-make-with-clone /
;; sexp-write-symbol / sexp-write-str / sexp-int-make + the §122.E
;; raw-mem ops for String header decoding).
;;
;; cons-make-with-clone (Doc 120.E) is used everywhere a Cons cell is
;; written into the result-slot or a depth-level working slot that the
;; caller will own after parse_one returns.  This ensures NlConsBoxRef
;; refcounts are properly bumped so the Rust wrapper can drop the
;; slot-pool normally without double-freeing shared inner boxes.
;;
;; ABI shape:
;;
;;   nelisp_reader_parse_one(STR-PTR, CURSOR-SLOT, RESULT-SLOT,
;;                           SLOT-POOL, DEPTH) -> i64 status
;;
;; Args:
;;   STR-PTR     — `*const Sexp' source (Sexp::Str / Sexp::Symbol
;;                 payload bytes).
;;   CURSOR-SLOT — `*mut Sexp' holding `Sexp::Int(current-cursor)';
;;                 read via `sexp-int-unwrap', written via the lexer's
;;                 cursor-out-slot arg.  Shared between iterations.
;;   RESULT-SLOT — `*mut Sexp', pre-Nil; receives the parsed form.
;;   SLOT-POOL   — `*const Sexp::Vector(N)' of pre-Nil slots.  Layout:
;;                   slot 0:  SCRATCH-MUTSTR (Sexp::MutStr; reset
;;                            between lex calls by the parser).
;;                   slot 1:  PAYLOAD-SLOT  (= lexer's text Sexp::Str
;;                            output; consumed before next lex).
;;                   slot 2:  CONST-NIL    — left Sexp::Nil forever as
;;                            a source for "this cell's cdr = nil".
;;                   slot 3:  read-label table and deepest used depth (reset per form).
;;                   slots 4 + 4d, 4d+1, 4d+2, 4d+3 (= per-depth
;;                            working slots):
;;                              +0  car / item
;;                              +1  cdr / tail
;;                              +2  head symbol (quote-wrap only)
;;                              +3  reserved / Str-staging
;;   DEPTH       — i64 recursion depth (= caller-provided; the safe
;;                 Rust wrapper passes 0).
;;
;; Returns: i64.  1 = success, 2 = end of input (no form, not an
;; error), anything else (-1, 0) = error.  On
;; error, `*RESULT-SLOT' is `Sexp::Nil'.
;;
;; Decoding strategy for lexer payloads:
;;   Int  (kind 20): walk the payload Sexp::Str via `str-byte-at' +
;;                   `str-len' (§101.C) using a digit loop with
;;                   sign handling; write via `sexp-int-make' (§100.B).
;;   Sym  (kind 23): extract bytes-ptr + len from the payload
;;                   Sexp::Str header (offsets 16 / 24 per
;;                   `nelisp-sexp-layout.el') via `ptr-read-u64'
;;                   (§122.E), call `sexp-write-symbol' (§122.A) so
;;                   the new Sexp::Symbol owns its own String (= the
;;                   payload-slot is free for reuse).  Recognise
;;                   "nil" / "t" specially (= produce Sexp::Nil /
;;                   Sexp::T inline).
;;   Str  (kind 22): same as Sym but `sexp-write-str' + no nil/t
;;                   recognition.
;;   Char (kind 24): walk the payload body bytes (= what came after
;;                   `?').  Single ASCII byte -> codepoint.  Leading
;;                   `\\' triggers escape decoding: named escapes
;;                   (n/t/r/s/e/b/d/a/f/v/0), `\\xHH' hex, `\\C-X'
;;                   control, `\\M-X' Meta (= base | 0x8000000).
;;                   Result via `sexp-int-make'.
;;   RadixInt (kind 25): payload first byte = base marker
;;                       (`x'=hex/`o'=oct/`b'=bin); remaining bytes =
;;                       optional sign + digits + underscores.  Loop
;;                       multiplying accumulator by base; result via
;;                       `sexp-int-make'.
;;
;; Quote-family desugar: each prefix `'`, `` ` ``, `,`, `,@`, `#''
;; becomes `(HEAD INNER)' via two cons-make-with-clones (= (cons HEAD
;; (cons INNER nil))).  HEAD symbol bytes are pushed into
;; SCRATCH-MUTSTR via `mut-str-push-byte' then finalised +
;; retag-byte-overwritten to Sexp::Symbol.

;;; Code:

(require 'nelisp-value-width)

(defconst nelisp-cc-reader-parser--radix-fast-bits
  (- (nelisp-value-width-constant lp64 :fixnum-bits) 2)
  "Magnitude bits admitted to the conservative native radix path.")

(defconst nelisp-cc-reader-parser--source
  `(seq

    ;; ===========================================================
    ;; `prog2 EFFECT VAL' — side-effect sequencer.
    ;; ===========================================================

    (defun nelisp_reader_p_prog2 (_eff val) val)

    ;; ===========================================================
    ;; Slot-pool indexing helpers (= compute slot index for the
    ;; per-depth working slots).  Slot 3 stores read-label state;
    ;; each depth gets 4 slots starting at offset (4 + d*4).
    ;; ===========================================================

    (defun nelisp_reader_p_car_idx   (d) (+ 4 (* d 4)))
    (defun nelisp_reader_p_cdr_idx   (d) (+ 5 (* d 4)))
    (defun nelisp_reader_p_head_idx  (d) (+ 6 (* d 4)))
    (defun nelisp_reader_p_spare_idx (d) (+ 7 (* d 4)))

    ;; ===========================================================
    ;; Slot address helper (Doc 147 Phase 1.5 Group P).  The slot-pool
    ;; is now a RAW 32B-slot buffer (alloc-bytes (* cap 32) 8) rather
    ;; than a GC-managed Sexp::Vector.  Slot N lives at BASE + N*32.
    ;; This is a pure idempotent address — exactly like the old
    ;; `vector-ref-ptr' on a 32B-stride Vector — so recursive
    ;; write-through composes identically.
    ;; ===========================================================

    (defun nelisp_reader_p_slot (base n) (+ base (* n 32)))

    ;; The token and hash scratch slots remain physical Sexp views. Value
    ;; slots carry WORDs, identified explicitly for the mixed-pool GC walker.
    ;; Clearing a parse slot clears the marker together with its contents.
    (defun nelisp_reader_p_word_slot_set (slot word)
      (seq (ptr-write-u64 slot 24 215)
           (ptr-write-u64 slot 0 word) word))

    ;; ===========================================================
    ;; Reader depth guard.  Mirrors `nelisp_eval_call_stash_excessive_
    ;; lisp_nesting' (scripts/nelisp-standalone-build.el, the eval-side
    ;; `rec_max' guard) for the recursive-descent parser above: every
    ;; nesting level costs 4 slots starting at (4 + d*4) in SLOT-POOL,
    ;; and nothing checked that against the pool's actual allocation
    ;; before this fix.  Past the bound, `nelisp_reader_p_slot' keeps
    ;; computing addresses that walk off the caller's `alloc-bytes'
    ;; region into whatever the flat arena placed next -- silently, the
    ;; same way an unchecked C buffer overrun would.  Measured
    ;; 2026-08-22 on the CLI driver's fixed 32768-slot pool (see
    ;; `driver' in nelisp-standalone-build.el, register @268436448):
    ;; well past the bound (depth 100k-200k) the corruption reads back
    ;; as a plausible-looking value (print truncated to ~8192 opens/
    ;; closes -- the printer is not at fault, see the CLI driver's own
    ;; comment); far enough past it (~2,000,000) the walk finally
    ;; leaves mapped memory and the process SIGSEGVs.  The bound is
    ;; read from the SAME register every parse-loop entry point
    ;; (`bf_load_readable' / `bf_eval_source_string' /
    ;; `bf_read_all_from_string_native' / the CLI driver) already
    ;; writes ITS pool's slot capacity into before running a parse loop
    ;; and restores afterward, so this guard is exact for whichever
    ;; pool is live instead of one fixed number that would be wrong
    ;; for most callers (their pools range from 256 to 4,194,304
    ;; slots).  The -8 margin below covers the widest per-depth slot
    ;; offset (`spare_idx' = 7 + d*4) plus one word of slack.
    ;; ===========================================================

    (defun nelisp_reader_p_pool_cap () (heap-read-u64 268436448 0))
    (defun nelisp_reader_p_max_depth ()
      (/ (- (nelisp_reader_p_pool_cap) 8) 4))
    ;; Arity 2 (even, with a `_pad'), matching `nelisp_eval_call_stash_
    ;; excessive_lisp_nesting''s `(_env rec_max)' shape (scripts/nelisp-
    ;; standalone-build.el) rather than the natural single-argument shape --
    ;; this codebase's other "arity N (even)" comments document a SysV
    ;; AMD64 stack-alignment requirement at static-emit call sites, and
    ;; kept even here for the same reason.  `(not ...)' is the actual
    ;; primitive this DSL does not support (0 hits inside any AOT `(seq
    ;; ...)' blob in the whole tree, vs. host-Emacs generator code where it
    ;; is common) -- an earlier draft calling `(not (nelisp_reader_p_depth_
    ;; ok_p depth))' segfaulted even with `depth_ok_p''s body hardcoded to
    ;; return 1 unconditionally, which is why the call site below compares
    ;; the result to 0 explicitly instead.
    ;; Also records the deepest level this read reached in slot 3 (+16),
    ;; next to the label table pointer, so `nelisp_reader_p_clear_used' knows which
    ;; slots to clear when the read ends.
    (defun nelisp_reader_p_depth_ok_p (pool d)
      (seq
       (if (> d (heap-read-u64 (nelisp_reader_p_slot pool 3) 16))
           (ptr-write-u64 (nelisp_reader_p_slot pool 3) 16 d)
         0)
       (< (nelisp_reader_p_spare_idx d) (nelisp_reader_p_pool_cap))))

    ;; Zero slots FROM..TO-1 of POOL.
    (defun nelisp_reader_p_zero_slots (pool from to)
      (let* ((a (nelisp_reader_p_slot pool from))
             (e (nelisp_reader_p_slot pool to)))
        (seq
         (while (< a e)
           (seq (ptr-write-u64 a 0 0) (setq a (+ a 8))))
         0)))

    ;; Clear every slot one read used once it ends, so no stale Sexp is left
    ;; in a pool that outlives the read.  A form-boundary collection does not
    ;; walk pool slots (`nl_gc_collect_form_boundary'), so whatever only a
    ;; stale slot referenced is freed there and its memory reused.  A later
    ;; mid-form collection (`nl_gc_midform_collect') walks every slot of a
    ;; recorded frame's pool, and a stale slot's tag then describes an object
    ;; that is no longer there.  Measured on Windows (F1B, 2026-10-17): a
    ;; tag-6 MutStr left in the token payload slot named memory that held a
    ;; live cons box.  The MutStr arm of `nl_gc_mark_slot' set that box's
    ;; mark bit without tracing its car, the real cons trace then stopped at
    ;; "already marked", and the car block was swept and reused.  The read's
    ;; value is in RESULT-SLOT, outside the pool; label entries are resolved
    ;; by now.  Cleared: scratch, payload and label header (slots 0-3), the
    ;; per-depth slots down to the deepest level reached and the context slot
    ;; at PARSE-CAP.
    (defun nelisp_reader_p_clear_used (pool parse-cap)
      (let* ((deepest (heap-read-u64 (nelisp_reader_p_slot pool 3) 16))
             (low-end (+ (nelisp_reader_p_spare_idx deepest) 1)))
        (seq
         (nelisp_reader_p_zero_slots
          pool 0 (if (< low-end parse-cap) low-end parse-cap))
         (nelisp_reader_p_zero_slots pool parse-cap (+ parse-cap 1))
         0)))
    (defun nelisp_reader_p_stash_excessive_nesting (max-depth _pad)
      (let* ((sig-tag (alloc-bytes (vw-slot) 8)) (sig-val (alloc-bytes (vw-slot) 8)) (tag-buf (alloc-bytes 24 1)))
        (seq
         ;; "excessive-lisp-nesting" (22 bytes) -- the same condition
         ;; symbol the eval-side guard raises, so both land in one
         ;; `(condition-case e (...) (error ...))' clause.
         (ptr-write-u64 tag-buf 0 8532477908489566309)
         (ptr-write-u64 (+ tag-buf 8) 0 7939125359116299621)
         (ptr-write-u64 (+ tag-buf 16) 0 113723913302885)
         (nl_alloc_symbol tag-buf 22 sig-tag)
         (ptr-write-u64 sig-val 0 2)
         (ptr-write-u64 (+ sig-val 8) 0 max-depth)
         (ptr-write-u64 (+ sig-val 16) 0 0)
         (ptr-write-u64 (+ sig-val 24) 0 0)
         (nl_exit_signal_w sig-tag sig-val)
         -1)))

    ;; Doc 215 word ABI: when a reader failure left no signal stashed (the
    ;; legacy callers raised `invalid-read-syntax' themselves), stash the same
    ;; condition for SRC; a signal already stashed (nesting, raw byte) is kept.
    (defun nelisp_reader_p_fail_syntax (str-ptr)
      (if (= (heap-read-u64 268435472 0) 1) 0
        (seq (bf_read_syntax_error str-ptr) 0)))

    (defun nelisp_reader_p_stash_raw_byte_unrepresentable ()
      (let* ((sig-tag (alloc-bytes (vw-slot) 8)) (sig-val (alloc-bytes (vw-slot) 8)) (tag-buf (alloc-bytes 32 1)))
        (seq
         ;; "nelisp-raw-byte-unrepresentable" (31 bytes), the same condition
         ;; used by concat/format/string-to-multibyte in the runtime.
         (ptr-write-u64 tag-buf 0 8227355735268025710)
         (ptr-write-u64 (+ tag-buf 8) 0 3271148769041545057)
         (ptr-write-u64 (+ tag-buf 16) 0 8315178114073390709)
         (ptr-write-u64 (+ tag-buf 24) 0 28548142445391461)
         (nl_alloc_symbol tag-buf 31 sig-tag)
         (ptr-write-u64 sig-val 0 0)
         (ptr-write-u64 (+ sig-val 8) 0 0)
         (ptr-write-u64 (+ sig-val 16) 0 0)
         (ptr-write-u64 (+ sig-val 24) 0 0)
         (nl_exit_signal_w sig-tag sig-val)
         -1)))

    ;; ===========================================================
    ;; ASCII digit predicate.
    ;; ===========================================================

    (defun nelisp_reader_p_is_digit (b)
      (if (>= b 48) (if (<= b 57) 1 0) 0))

    ;; ===========================================================
    ;; atoi over a Sexp::Str payload — sign + digit loop.
    ;; ===========================================================

    (defun nelisp_reader_p_atoi_step (str-ptr i n acc)
      (if (>= i n)
          acc
        (if (= (nelisp_reader_p_is_digit (str-byte-at str-ptr i)) 1)
            (nelisp_reader_p_atoi_step
             str-ptr (+ i 1) n
             (+ (* acc 10) (- (str-byte-at str-ptr i) 48)))
          acc)))

    (defun nelisp_reader_p_atoi (str-ptr)
      (if (>= (str-len str-ptr) 1)
          (cond
           ((= (str-byte-at str-ptr 0) 45)
            (- 0 (nelisp_reader_p_atoi_step
                  str-ptr 1 (str-len str-ptr) 0)))
           ((= (str-byte-at str-ptr 0) 43)
            (nelisp_reader_p_atoi_step
             str-ptr 1 (str-len str-ptr) 0))
           (t (nelisp_reader_p_atoi_step
               str-ptr 0 (str-len str-ptr) 0)))
        0))

    ;; ===========================================================
    ;; "nil" / "t" name recognition (byte compare).
    ;; ===========================================================

    (defun nelisp_reader_p_is_nil_name (str-ptr)
      (if (= (str-len str-ptr) 3)
          (if (= (str-byte-at str-ptr 0) 110)
              (if (= (str-byte-at str-ptr 1) 105)
                  (if (= (str-byte-at str-ptr 2) 108) 1 0)
                0)
            0)
        0))

    (defun nelisp_reader_p_is_t_name (str-ptr)
      (if (= (str-len str-ptr) 1)
          (if (= (str-byte-at str-ptr 0) 116) 1 0)
        0))

    ;; ===========================================================
    ;; Copy Sexp::Str header members from SRC-STR-SLOT into a
    ;; fresh Sexp::Symbol / Sexp::Str at DEST-SLOT.  See
    ;; nelisp-sexp-layout.el for the offsets 16 / 24.
    ;; ===========================================================

    (defun nelisp_reader_p_non_ascii (name i n)
      (if (>= i n) 0
        (if (>= (str-byte-at name i) 128) 1
          (nelisp_reader_p_non_ascii name (+ i 1) n))))

    (defun nelisp_reader_p_symbol_name_kind (source name)
      ;; Symbol names inherit the reader input's representation, including
      ;; multibyte ASCII. Set it before the canonical name is registered.
      (let* ((tag (sexp-tag source))
             (unibyte (if (or (= tag 14) (= tag 15))
                          ;; File bytes that are UTF-8 decode, as in GNU.
                          (if (and (= (ptr-read-u8 source 1) 1)
                                   (= (nelisp_reader_p_non_ascii name 0 (str-len name)) 1))
                              0 1)
                        0))
             (header (nl_string_view_header name)))
        (if (/= header 0)
            (let* ((bytes (nl_string_nbytes header)))
              ;; This is an explicit representation change on a fresh
              ;; token, not a stale ABI view changing its owner's flags.
              (ptr-write-u64 header 0
                             (if (= unibyte 1) bytes
                               (nl_string_char_count (ptr-read-u64 header 24) bytes)))
              (ptr-write-u64 header 8 (if (= unibyte 1) -1 bytes))
              (nl_string_store_view (vw-ref string header) name) 1)
          (if (= unibyte 1) (ptr-write-u8 name 0 14)
            (seq (ptr-write-u8 name 0 5)
                 (ptr-write-u64 name 8
                                (logior (heap-read-u64 name 8) 4611686018427387904)))))))

    (defun nelisp_reader_p_copy_symbol (dest-slot src-str-slot)
      ;; The direct allocator also installs a stable name-Sexp edge for the
      ;; interned symbol; the reader token slot itself is scratch storage.
      (let* ((rc (nl_alloc_symbol_named
                  (heap-read-u64 src-str-slot 16)
                  (heap-read-u64 src-str-slot 24)
                  src-str-slot
                  dest-slot)))
        ;; Doc 226 D9 stage 3.1: the symbol gets its object when it is read.
        (seq (if (= rc 0) 0 (extern-call nl_symobj_note dest-slot)) rc)))

    (defun nelisp_reader_p_make_uninterned_symbol (dest-slot src-str-slot)
      (let* ((identity (nl_next_symbol_identity)))
        (if (= (nl_alloc_uninterned_symbol_named
                (heap-read-u64 src-str-slot 16)
                (heap-read-u64 src-str-slot 24)
                identity src-str-slot dest-slot) 0)
            -1 1)))

    ;; A unibyte token (the lexer's tag 14: a raw-byte escape or an all-ASCII literal) is copied with
    ;; the unibyte allocator.  The canonical header owns the representation, so the old way -- allocate
    ;; with the byte-count heuristic of `nl_alloc_str', then write 14 into the view's tag byte -- left a
    ;; unibyte view over a multibyte header: "\300\207" read as one multibyte character, the byte-code
    ;; strings of every .elc loaded as multibyte strings whose length and aref disagree (args-out-of-range
    ;; when a restored image printed a byte-code function).
    (defun nelisp_reader_p_copy_str (dest-slot src-str-slot)
      (if (= (sexp-tag src-str-slot) 14)
          (nl_alloc_unibyte_str
           (heap-read-u64 src-str-slot 16)
           (heap-read-u64 src-str-slot 24)
           dest-slot)
        (sexp-write-str
         dest-slot
         (heap-read-u64 src-str-slot 16)
         (heap-read-u64 src-str-slot 24))))

    ;; ===========================================================
    ;; Hex-digit decoder.  Returns 0..15 for `0'..`9'/`a'..`f'/`A'..`F',
    ;; -1 otherwise.
    ;; ===========================================================

    (defun nelisp_reader_p_hex_digit (b)
      (cond
       ((>= b 48) (if (<= b 57) (- b 48)
                    (if (>= b 97) (if (<= b 102) (+ (- b 97) 10) -1)
                      (if (>= b 65) (if (<= b 70) (+ (- b 65) 10) -1)
                        -1))))
       (t -1)))

    ;; ===========================================================
    ;; Radix-int decode (kind 25 payload).
    ;;
    ;; Payload first byte = base marker `x'/`o'/`b'.  Remaining bytes
    ;; = optional sign + base-N digits + optional `_' separators.
    ;; Loop multiplying accumulator by BASE; digit < BASE expected.
    ;; ===========================================================

    (defun nelisp_reader_p_radix_step (str-ptr i n base acc)
      (if (>= i n)
          acc
        (cond
         ;; Underscore: skip silently.
         ((= (str-byte-at str-ptr i) 95)
          (nelisp_reader_p_radix_step str-ptr (+ i 1) n base acc))
         (t
          (nelisp_reader_p_radix_dispatch
           str-ptr i n base acc
           (nelisp_reader_p_hex_digit (str-byte-at str-ptr i)))))))

    (defun nelisp_reader_p_radix_dispatch (str-ptr i n base acc digit)
      ;; If DIGIT is negative OR >= BASE, bail (= leave ACC as-is).
      (if (< digit 0)
          acc
        (if (>= digit base)
            acc
          (nelisp_reader_p_radix_step
           str-ptr (+ i 1) n base
           (+ (* acc base) digit)))))

    ;; GNU's `read_integer' rules for a kind-25 payload [marker][sign][digits]:
    ;; the token is valid only when it has at least one digit and every digit
    ;; belongs to BASE.  Returns the number of SIGNIFICANT digits (leading zeros
    ;; excluded), or -1 for an invalid token; `_', `.', a letter past BASE and an
    ;; empty body all give -1 and decline the form to the interpreted reader, which
    ;; reads `#x1_0' as 1 followed by a symbol and signals GNU's "integer, radix
    ;; N" for the rest.  Before this check the decoder silently stopped at the
    ;; first bad byte and wrapped on overflow (`#xffffffffffffffffffff' was -1).
    (defun nelisp_reader_p_radix_sig_step (str-ptr i n base sig seen)
      (if (>= i n)
          (if (> seen 0) sig -1)
        (let* ((d (nelisp_reader_p_hex_digit (str-byte-at str-ptr i))))
          (if (< d 0)
              -1
            (if (>= d base)
                -1
              (nelisp_reader_p_radix_sig_step
               str-ptr (+ i 1) n base
               (if (= sig 0) (if (= d 0) 0 1) (+ sig 1))
               (+ seen 1)))))))

    (defun nelisp_reader_p_radix_base (payload-slot)
      (let* ((marker (str-byte-at payload-slot 0)))
        (if (= marker 120) 16 (if (= marker 111) 8 (if (= marker 98) 2 0)))))

    (defun nelisp_reader_p_radix_sig (payload-slot)
      (let* ((base (nelisp_reader_p_radix_base payload-slot))
             (n (str-len payload-slot))
             (start (if (>= n 2)
                        (if (= (str-byte-at payload-slot 1) 45) 2
                          (if (= (str-byte-at payload-slot 1) 43) 2 1))
                      1)))
        (if (= base 0)
            -1
          (nelisp_reader_p_radix_sig_step payload-slot start n base 0 0))))

    ;; Value of a valid kind-25 token: SIG significant digits fit the fixnum
    ;; decoder when SIG * log2(BASE) <= 60 (15 hex, 20 octal, 60 binary digits);
    ;; longer tokens go through the bignum-aware reader, which writes back a
    ;; fixnum when the value fits after all.
    (defun nelisp_reader_p_radix_value_w (payload-slot sig)
      (let* ((base (nelisp_reader_p_radix_base payload-slot))
             (maxsig (if (= base 16) ,(/ nelisp-cc-reader-parser--radix-fast-bits 4)
                       (if (= base 8) ,(/ nelisp-cc-reader-parser--radix-fast-bits 3)
                         ,nelisp-cc-reader-parser--radix-fast-bits))))
        (if (> sig maxsig)
            (nl_read_radix_or_bignum_w payload-slot base)
          (nl_imm_int (nelisp_reader_p_decode_radix payload-slot)))))

    (defun nelisp_reader_p_decode_radix (payload-slot)
      ;; Payload layout: [base-byte] [opt-sign] [digits...].  We have
      ;; already consumed byte 0 to dispatch on BASE.
      (nelisp_reader_p_decode_radix_dispatch
       payload-slot
       (str-byte-at payload-slot 0)))

    (defun nelisp_reader_p_decode_radix_dispatch (payload-slot base-byte)
      (cond
       ;; `x' -> base 16.
       ((= base-byte 120)
        (nelisp_reader_p_decode_radix_signed payload-slot 16))
       ;; `o' -> base 8.
       ((= base-byte 111)
        (nelisp_reader_p_decode_radix_signed payload-slot 8))
       ;; `b' -> base 2.
       ((= base-byte 98)
        (nelisp_reader_p_decode_radix_signed payload-slot 2))
       (t 0)))

    (defun nelisp_reader_p_decode_radix_signed (payload-slot base)
      ;; Handle optional `+'/`-' sign at byte 1.  Loop starts at byte 2
      ;; if signed, byte 1 otherwise.
      (if (>= (str-len payload-slot) 2)
          (cond
           ((= (str-byte-at payload-slot 1) 45)
            (- 0 (nelisp_reader_p_radix_step
                  payload-slot 2 (str-len payload-slot) base 0)))
           ((= (str-byte-at payload-slot 1) 43)
            (nelisp_reader_p_radix_step
             payload-slot 2 (str-len payload-slot) base 0))
           (t
            (nelisp_reader_p_radix_step
             payload-slot 1 (str-len payload-slot) base 0)))
        0))

    ;; ===========================================================
    ;; Char-literal decode (kind 24 payload).
    ;;
    ;; Payload = the body bytes AFTER the leading `?'.  Two shapes:
    ;;   - One UTF-8 codepoint X      -> codepoint X.
    ;;   - `\\X...' escape sequence   -> named escape / hex / C- / M-.
    ;;
    ;; Mirror `build-tool/src/reader/lexer.rs::read_char_literal'.
    ;; ===========================================================

    (defun nelisp_reader_p_decode_utf8_char (payload-slot)
      (let ((n (str-len payload-slot)))
        (cond
         ((= n 1)
          (str-byte-at payload-slot 0))
         ((= n 2)
          (+ (* (logand (str-byte-at payload-slot 0) 31) 64)
             (logand (str-byte-at payload-slot 1) 63)))
         ((= n 3)
          (+ (* (logand (str-byte-at payload-slot 0) 15) 4096)
             (+ (* (logand (str-byte-at payload-slot 1) 63) 64)
                (logand (str-byte-at payload-slot 2) 63))))
         ((= n 4)
          (+ (* (logand (str-byte-at payload-slot 0) 7) 262144)
             (+ (* (logand (str-byte-at payload-slot 1) 63) 4096)
                (+ (* (logand (str-byte-at payload-slot 2) 63) 64)
                   (logand (str-byte-at payload-slot 3) 63)))))
         (t 0))))

    (defun nelisp_reader_p_decode_char (payload-slot)
      (let* ((n (str-len payload-slot))
             (escaped (if (and (> n 0) (= (str-byte-at payload-slot 0) 92)) 1 0))
             (packed (nelisp_reader_escape_scan payload-slot escaped n escaped 0 0 0)))
        (if (< packed 0) 0 (logand packed 2147483647))))

    (defun nelisp_reader_p_decode_char_escape (payload-slot start esc-byte)
      ;; START points at the escape selector byte (= byte AFTER `\\').
      (cond
       ;; Named single-letter escapes.
       ((= esc-byte 110) 10)        ; \\n -> LF
       ((= esc-byte 116) 9)         ; \\t -> TAB
       ((= esc-byte 114) 13)        ; \\r -> CR
       ((= esc-byte 92) 92)         ; \\\\ -> backslash
       ((= esc-byte 39) 39)         ; \\' -> '
       ((= esc-byte 34) 34)         ; \\" -> "
       ((= esc-byte 115) 32)        ; \\s -> space
       ((= esc-byte 101) 27)        ; \\e -> ESC
       ((= esc-byte 98) 8)          ; \\b -> backspace
       ((= esc-byte 100) 127)       ; \\d -> delete
       ((= esc-byte 97) 7)          ; \\a -> bell
       ((= esc-byte 102) 12)        ; \\f -> form feed
       ((= esc-byte 118) 11)        ; \\v -> vertical tab
       ((= esc-byte 48) 0)          ; \\0 -> NUL
       ;; \\xHH -> 2 hex digits.
       ((= esc-byte 120)
        (nelisp_reader_p_decode_char_hex
         payload-slot (+ start 1)))
       ;; \\C-X -> control modifier.
       ((= esc-byte 67)
        (nelisp_reader_p_decode_char_ctrl
         payload-slot (+ start 1)))
       ;; \\^X -> control modifier (caret synonym for `\\C-').
       ((= esc-byte 94)
        (nelisp_reader_p_decode_char_caret
         payload-slot (+ start 1)))
       ;; \\M-X -> meta modifier (set bit 27 = 0x8000000).
       ((= esc-byte 77)
        (nelisp_reader_p_decode_char_meta
         payload-slot (+ start 1)))
       ;; Doc 51 Phase 3-A''-1 — unknown `\\X' = literal X.
       (t esc-byte)))

    (defun nelisp_reader_p_decode_char_hex (payload-slot start)
      ;; \\xHH — 2 hex digits at START / START+1.
      (if (>= (str-len payload-slot) (+ start 2))
          (+ (* (nelisp_reader_p_hex_digit
                 (str-byte-at payload-slot start)) 16)
             (nelisp_reader_p_hex_digit
              (str-byte-at payload-slot (+ start 1))))
        0))

    (defun nelisp_reader_p_decode_char_ctrl (payload-slot start)
      ;; \\C-X — expect `-' at START, then the control target at START+1.
      ;; Control char = (byte & 0x1f), except `?' denotes DEL (127).
      (if (>= (str-len payload-slot) (+ start 2))
          (if (= (str-byte-at payload-slot start) 45)
              (if (= (str-byte-at payload-slot (+ start 1)) 63)
                  127
                (logand (str-byte-at payload-slot (+ start 1)) 31))
            0)
        0))

    (defun nelisp_reader_p_decode_char_caret (payload-slot start)
      ;; \\^X — START points directly at the control target.
      (if (>= start (str-len payload-slot))
          0
        (if (= (str-byte-at payload-slot start) 63)
            127
          (logand (str-byte-at payload-slot start) 31))))

    (defun nelisp_reader_p_decode_char_meta (payload-slot start)
      ;; \\M-X — expect `-' at START, then the meta target at START+1.
      ;; Meta char = (base | 0x8000000).  Handles single-byte target
      ;; only (= nested \\M-\\C-x is left to the Rust fallback path
      ;; for now; that path is deeply rare in the bootstrap subset).
      (if (>= (str-len payload-slot) (+ start 2))
          (if (= (str-byte-at payload-slot start) 45)
              (nelisp_reader_p_decode_char_meta_target
               payload-slot (+ start 1))
            0)
        0))

    (defun nelisp_reader_p_decode_char_meta_target (payload-slot at)
      ;; AT points at the byte after `M-'.  Handle nested `\\C-X' /
      ;; named escape inside Meta; otherwise the raw byte.
      (if (= (str-byte-at payload-slot at) 92)
          ;; \\M-\\X — nested escape.
          (if (>= (str-len payload-slot) (+ at 2))
              (logior
               (nelisp_reader_p_decode_char_meta_nested
                payload-slot (+ at 1)
                (str-byte-at payload-slot (+ at 1)))
               134217728)             ; 0x8000000
            0)
        ;; Raw byte target.
        (logior (str-byte-at payload-slot at) 134217728)))

    (defun nelisp_reader_p_decode_char_meta_nested (payload-slot start inner)
      (cond
       ;; \\M-\\C-X: control over the byte at START+2.
       ((= inner 67)
        (if (>= (str-len payload-slot) (+ start 3))
            (if (= (str-byte-at payload-slot (+ start 1)) 45)
                (if (= (str-byte-at payload-slot (+ start 2)) 63)
                    127
                  (logand (str-byte-at payload-slot (+ start 2)) 31))
              0)
          0))
       ((= inner 94)
        (nelisp_reader_p_decode_char_caret payload-slot (+ start 1)))
       ((= inner 110) 10)
       ((= inner 116) 9)
       ((= inner 114) 13)
       (t inner)))

    ;; Complete modifier-chain decoder used by `decode_char'.  The older
    ;; single-prefix helpers above remain for ABI stability, but no longer
    ;; drive the production path.
    (defun nelisp_reader_p_decode_char_resolve (chr modifiers)
      ;; Control folds only GNU's ASCII control range.  For any other target
      ;; the control event bit remains pending on the character literal.
      (if (= (logand modifiers 67108864) 67108864)
          (cond
           ((= chr 63) (+ 127 (- modifiers 67108864)))
           ((and (>= chr 64) (<= chr 95))
            (+ (logand chr 31) (- modifiers 67108864)))
           ((and (>= chr 97) (<= chr 122))
            (+ (logand chr 31) (- modifiers 67108864)))
           (t (+ chr modifiers)))
        (+ chr modifiers)))

    (defun nelisp_reader_p_decode_char_base
        (payload-slot at modifiers selector escaped)
      (nelisp_reader_p_decode_char_resolve
       (if (= escaped 0)
           selector
         (cond
          ((= selector 110) 10)
          ((= selector 116) 9)
          ((= selector 114) 13)
          ((= selector 115) 32)
          ((= selector 101) 27)
          ((= selector 98) 8)
          ((= selector 100) 127)
          ((= selector 97) 7)
          ((= selector 102) 12)
          ((= selector 118) 11)
          ((= selector 48) 0)
          ((= selector 120)
           (nelisp_reader_p_decode_char_hex payload-slot (+ at 1)))
          (t selector)))
       modifiers))

    (defun nelisp_reader_p_decode_char_modifier
        (payload-slot at modifiers escaped)
      (if (>= at (str-len payload-slot))
          0
        (let* ((selector (str-byte-at payload-slot at)))
          (cond
           ;; Meta/Shift/Hyper/Alt/Super.
           ((and (= escaped 1)
                 (or (= selector 77) (= selector 83) (= selector 72)
                     (= selector 65)
                     (and (= selector 115)
                          (< (+ at 1) (str-len payload-slot))
                          (= (str-byte-at payload-slot (+ at 1)) 45))))
            (if (or (>= (+ at 1) (str-len payload-slot))
                    (= (= (str-byte-at payload-slot (+ at 1)) 45) 0))
                0
              (let* ((next (+ at 2))
                     (bit (cond
                           ((= selector 77) 134217728)
                           ((= selector 83) 33554432)
                           ((= selector 72) 16777216)
                           ((= selector 65) 4194304)
                           (t 8388608))))
                (if (and (< next (str-len payload-slot))
                         (= (str-byte-at payload-slot next) 92))
                    (nelisp_reader_p_decode_char_modifier
                     payload-slot (+ next 1) (logior modifiers bit) 1)
                  (nelisp_reader_p_decode_char_modifier
                   payload-slot next (logior modifiers bit) 0)))))
           ;; Control and caret synonym.
           ((and (= escaped 1) (= selector 67))
            (if (or (>= (+ at 1) (str-len payload-slot))
                    (= (= (str-byte-at payload-slot (+ at 1)) 45) 0))
                0
              (let* ((next (+ at 2)))
                (if (and (< next (str-len payload-slot))
                         (= (str-byte-at payload-slot next) 92))
                    (nelisp_reader_p_decode_char_modifier
                     payload-slot (+ next 1)
                     (logior modifiers 67108864) 1)
                  (nelisp_reader_p_decode_char_modifier
                   payload-slot next (logior modifiers 67108864) 0)))))
           ((and (= escaped 1) (= selector 94))
            (let* ((next (+ at 1)))
              (if (and (< next (str-len payload-slot))
                       (= (str-byte-at payload-slot next) 92))
                  (nelisp_reader_p_decode_char_modifier
                   payload-slot (+ next 1)
                   (logior modifiers 67108864) 1)
                (nelisp_reader_p_decode_char_modifier
                 payload-slot next (logior modifiers 67108864) 0))))
           (t
            (nelisp_reader_p_decode_char_base
             payload-slot at modifiers selector escaped))))))

    ;; ===========================================================
    ;; Materialise a leaf token into RESULT-SLOT.  RESULT-SLOT
    ;; must be pre-Nil on entry.  Returns 1 on success.
    ;; ===========================================================

    (defun nelisp_reader_p_leaf (kind result-slot payload-slot)
      (let* ((w (nelisp_reader_p_leaf_w kind 0 payload-slot)))
        (if (= w (vw-exit)) -1
          (if (= w (vw-decline)) 2 (seq (nl_abi_word_to_rc w result-slot) 1)))))
    ;; Doc 215: produce the WORD directly; legacy callers retain their slot ABI.
    (defun nelisp_reader_p_leaf_w (kind _pad payload-slot)
      (cond
       ((= kind 20) (nl_read_int_or_bignum_w payload-slot 0))
       ((= kind 22)
        (let ((object (alloc-bytes (vw-slot) 8)))
          (seq (nelisp_reader_p_copy_str object payload-slot) object)))
       ((= kind 23)
        (cond ((= (nelisp_reader_p_is_nil_name payload-slot) 1) (vw-nil))
              ((= (nelisp_reader_p_is_t_name payload-slot) 1) (vw-t))
              (t (let* ((w (nl_alloc_symbol_named_w
                            (heap-read-u64 payload-slot 16)
                            (heap-read-u64 payload-slot 24) payload-slot 0)))
                   ;; Doc 226 D9 stage 3.1/3.4: the symbol gets its object when it is
                   ;; read, and the reader answers that object's WORD.
                   (if (= w (vw-exit)) (vw-exit) (extern-call nl_symobj_of w))))))
       ((= kind 24) (nl_imm_int (nelisp_reader_p_decode_char payload-slot)))
       ((= kind 25)
        (let* ((sig (nelisp_reader_p_radix_sig payload-slot)))
          (if (< sig 0)
              (nl_abi_fail -1 0)
            (nelisp_reader_p_radix_value_w payload-slot sig))))
       ((= kind 21)
        (let ((object (alloc-bytes (vw-slot) 8)))
          (if (= (extern-call nl_str_to_float
                              (heap-read-u64 payload-slot 16)
                              (heap-read-u64 payload-slot 24) object) 1)
              object
            (nl_abi_fail 0 0))))
       (t (nl_abi_fail -1 0))))

    ;; ===========================================================
    ;; Reset the scratch-mutstr (= drain it for the next lex run).
    ;; ===========================================================

    ;; The scratch MutStr is created once per parse (`nelisp_reader_p_init_scratch')
    ;; and only emptied per token: `mut-str-finalize' clones it, so the buffer
    ;; is never shared.  A slot that is not a MutStr yet is made one here.
    (defun nelisp_reader_p_init_scratch (scratch-slot)
      (mut-str-make-empty scratch-slot 64))
    (defun nelisp_reader_p_reset_scratch (scratch-slot)
      (if (= (heap-read-u8 scratch-slot 0) 6)
          (ptr-write-u64 (heap-read-u64 (+ scratch-slot 8) 0) 16 0)
        (mut-str-make-empty scratch-slot 64)))

    ;; ===========================================================
    ;; Drive one lex call.  Returns the i64 kind code.
    ;; ===========================================================

    (defun nelisp_reader_p_lex_one
        (str-ptr cursor-slot payload-slot scratch-slot)
      (nelisp_reader_p_prog2
       (nelisp_reader_p_reset_scratch scratch-slot)
       (extern-call nelisp_reader_lex_one
                    str-ptr
                    (sexp-int-unwrap cursor-slot)
                    payload-slot
                    cursor-slot
                    scratch-slot)))

    ;; ===========================================================
    ;; Build the Sexp::Symbol of one of the quote-family heads into HEAD-SLOT.
    ;; TAG-BYTE selects: 113 quote, 98 backquote, 99 comma, 100 comma-at,
    ;; 102 function.  Doc 226 D9 stage 3.4: GNU reads these as the interned
    ;; Qquote, Qbackquote, Qcomma, Qcomma_at and Qfunction, so the head is the
    ;; interned symbol's canonical view (find-or-insert in the intern table,
    ;; as for a leaf), whose object exists (`nl_symobj_note') and which every
    ;; store turns into its WORD.  A fresh string-backed view had no canonical
    ;; name buffer, so it stayed a view in 4,515 places of the cold image.
    ;; SCRATCH-SLOT is unused.  Returns 1 on success, 0 on unknown TAG-BYTE.
    (defun nelisp_reader_p_build_head_symbol
        (head-slot scratch-slot tag-byte)
      (let* ((bytes (alloc-bytes 8 1)))
        (cond
         ((= tag-byte 113)
          (seq (ptr-write-u64 bytes 0 435745158513)            ; quote
               (nl_alloc_symbol bytes 5 head-slot)
               (extern-call nl_symobj_note head-slot)
               1))
         ((= tag-byte 98)
          (seq (ptr-write-u64 bytes 0 96)                       ; `
               (nl_alloc_symbol bytes 1 head-slot)
               (extern-call nl_symobj_note head-slot)
               1))
         ((= tag-byte 99)
          (seq (ptr-write-u64 bytes 0 44)                       ; ,
               (nl_alloc_symbol bytes 1 head-slot)
               (extern-call nl_symobj_note head-slot)
               1))
         ((= tag-byte 100)
          (seq (ptr-write-u64 bytes 0 16428)                    ; ,@
               (nl_alloc_symbol bytes 2 head-slot)
               (extern-call nl_symobj_note head-slot)
               1))
         ((= tag-byte 102)
          (seq (ptr-write-u64 bytes 0 7957695015192261990)      ; function
               (nl_alloc_symbol bytes 8 head-slot)
               (extern-call nl_symobj_note head-slot)
               1))
         (t 0))))

    ;; ===========================================================
    ;; One open-addressed table per form, allocated on the first definition.
    ;; Keys encode label numbers, placeholders, backing object identities,
    ;; or definition order. A numeric label maps to its current value.
    ;; A pending placeholder stores a negative order code: even before a
    ;; reference arrives, odd afterward. It then maps to its replacement
    ;; if needed. During substitution, 4 marks a container on the current
    ;; traversal path and 2 a visited object. The parser has no evaluation
    ;; safepoint, so this scratch storage needs no GC roots. Header word 16
    ;; holds flags (fixups, opaque nested table). Word 24 holds the definition
    ;; order in its low half and the depth of open definitions in its high half.
    (defun nelisp_reader_p_label_bucket (table key)
      (let* ((mask (heap-read-u64 table 8))
             (k (logxor (sar key 2) (sar key 33)))
             (h (* (logxor k (sar k 16)) 73244475))
             (i (logand (logxor h (sar h 21)) mask))
             (entry (+ (+ table 32) (* 16 i)))
             (other (heap-read-u64 entry 0)))
        (seq
         (while (and (/= other 0) (/= other key))
           (seq (setq i (logand (+ i 1) mask))
                (setq entry (+ (+ table 32) (* 16 i)))
                (setq other (heap-read-u64 entry 0))))
         entry)))

    (defun nelisp_reader_p_label_get (table key)
      (if (= table 0) 0
        (heap-read-u64 (nelisp_reader_p_label_bucket table key) 8)))

    (defun nelisp_reader_p_label_grow (header table)
      (let* ((old-cap (if (= table 0) 0 (+ (heap-read-u64 table 8) 1)))
             (cap (if (= old-cap 0) 16 (* 2 old-cap)))
             (bytes (+ 32 (* 16 cap)))
             (fresh (alloc-bytes bytes 8))
             (i 0))
        (seq
         (extern-call nl_alloc_zero_fill fresh 0 bytes)
         (ptr-write-u64 fresh 8 (- cap 1))
         (if (= table 0) 0
           (seq
            (ptr-write-u64 fresh 0 (heap-read-u64 table 0))
            (ptr-write-u64 fresh 16 (heap-read-u64 table 16))
            (ptr-write-u64 fresh 24 (heap-read-u64 table 24))
            (while (< i old-cap)
              (let* ((entry (+ (+ table 32) (* 16 i))) (key (heap-read-u64 entry 0)))
                (seq
                 (if (= key 0) 0
                   (let* ((dest (nelisp_reader_p_label_bucket fresh key)))
                     (seq (ptr-write-u64 dest 0 key)
                          (ptr-write-u64 dest 8 (heap-read-u64 entry 8)))))
                 (setq i (+ i 1)))))
            (dealloc-bytes table (+ 32 (* 16 old-cap)) 8)))
         (ptr-write-u64 header 8 fresh)
         fresh)))

    (defun nelisp_reader_p_label_put (header key value)
      (let* ((table (heap-read-u64 header 8))
             (table (if (or (= table 0)
                            (> (* 2 (heap-read-u64 table 0)) (heap-read-u64 table 8)))
                        (nelisp_reader_p_label_grow header table) table))
             (entry (nelisp_reader_p_label_bucket table key)))
        (seq
         (if (= (heap-read-u64 entry 0) 0)
             (seq (ptr-write-u64 entry 0 key)
                  (ptr-write-u64 table 0 (+ (heap-read-u64 table 0) 1))) 0)
         (ptr-write-u64 entry 8 value))))

    (defun nelisp_reader_p_parse_label_def (str-ptr cursor-slot result-slot pool depth)
      (let* ((w (nelisp_reader_p_parse_label_def_w str-ptr cursor-slot 0 pool depth)))
        (if (= w (vw-exit)) -1
          (if (= w (vw-decline)) 2 (seq (nl_abi_word_to_rc w result-slot) 1)))))
    (defun nelisp_reader_p_parse_label_def_w (str-ptr cursor-slot _pad pool depth)
      (let* ((label (nl_imm_int (heap-read-u64 (nelisp_reader_p_slot pool 1) 8)))
             (header (nelisp_reader_p_slot pool 3))
             (placeholder (nelisp_cons_construct_w (vw-nil) (vw-nil) 0)))
        (seq
         (nelisp_reader_p_label_put header label placeholder)
         (let* ((table (heap-read-u64 header 8))
                (state (+ (heap-read-u64 table 24) 4294967297)))
           (seq (ptr-write-u64 table 24 state)
                (nelisp_reader_p_label_put header placeholder
                                           (- 0 (* 2 (logand state 4294967295))))))
         (let* ((w (nelisp_reader_p_parse_at_w str-ptr cursor-slot 0 pool (+ depth 1)))
                (table (heap-read-u64 header 8)))
           (seq
            (ptr-write-u64 table 24 (- (heap-read-u64 table 24) 4294967296))
            (if (or (= w (vw-exit)) (= w (vw-decline)) (= w placeholder))
                (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0)
              (let* ((entry (nelisp_reader_p_label_bucket table placeholder)))
                (if (= (nl_val_tag w) 7)
                    ;; GNU fills the original cons, including when the RHS
                    ;; is itself a different label's cons.
                    (seq (cons-set-car placeholder (nl_cons_car_word w))
                         (cons-set-cdr placeholder (nl_cons_cdr_word w))
                         (ptr-write-u64 entry 8 0)
                         placeholder)
                  (seq
                   (let* ((pending (heap-read-u64 entry 8)))
                     (if (= (logand pending 1) 1)
                         (seq (ptr-write-u64 entry 8 w)
                              (ptr-write-u64 table 16 (logior (heap-read-u64 table 16) 1))
                              (nelisp_reader_p_label_put header
                                                         (+ (* (- 0 (sar pending 1)) 4) 3) w))
                       (ptr-write-u64 entry 8 0)))
                   (nelisp_reader_p_label_put header label w)
                   w)))))))))

    (defun nelisp_reader_p_parse_label_ref (result-slot pool depth)
      (let* ((w (nelisp_reader_p_parse_label_ref_w 0 pool depth)))
        (if (= w (vw-exit)) -1
          (if (= w (vw-decline)) 2 (seq (nl_abi_word_to_rc w result-slot) 1)))))
    (defun nelisp_reader_p_parse_label_ref_w (_pad pool _depth)
      (let* ((table (heap-read-u64 (nelisp_reader_p_slot pool 3) 8))
             (label (nl_imm_int (heap-read-u64 (nelisp_reader_p_slot pool 1) 8)))
             (value (nelisp_reader_p_label_get table label)))
        (if (= value 0) (nl_abi_fail -1 0)
          (seq
           (if (= (nl_val_tag value) 7)
               (let* ((entry (nelisp_reader_p_label_bucket table value))
                      (pending (heap-read-u64 entry 8)))
                 (if (and (< pending 0) (= (logand pending 1) 0))
                     (ptr-write-u64 entry 8 (+ pending 1)) 0)) 0)
           value))))

    (defun nelisp_reader_p_label_replace_p (table value)
      ;; A finished cons can expose a subtree earlier than in GNU's walk.
      ;; Without an opaque table within a numbered definition, such a
      ;; subtree is still visible to the definition that owns the reference.
      (if (= (logand (heap-read-u64 table 16) 2) 0) 1
        (= (nelisp_reader_p_label_get table (nl_word_payload value)) 4)))

    (defun nelisp_reader_p_label_resolve_slots (object pool n tag)
      (let* ((i 0))
        (seq
         (while (< i n)
           (let* ((old (if (= tag 8) (nl_vector_slot_word object i)
                         (nl_record_slot_word object i)))
                  (new (nelisp_reader_p_label_resolve old pool)))
             (seq
              (if (= old new) 0
                (if (= tag 8) (vector-slot-set object i new)
                  (record-slot-set object i new)))
              (setq i (+ i 1)))))
         object)))

    (defun nelisp_reader_p_label_resolve_cons (object pool)
      ;; Iterate down list spines rather than using the C stack for each cdr.
      (let* ((cell object) (more 1) (header (nelisp_reader_p_slot pool 3)))
        (seq
         (while (= more 1)
           (let* ((old (nl_cons_car_word cell))
                  (new (nelisp_reader_p_label_resolve old pool))
                  (tail (nl_cons_cdr_word cell)))
             (seq
              (if (= old new) 0 (cons-set-car cell new))
              (if (= (nl_val_tag tail) 7)
                  (let* ((value (nelisp_reader_p_label_get (heap-read-u64 header 8) tail)))
                    (cond
                     ((= value 0)
                      (seq (nelisp_reader_p_label_put header tail 2)
                           (setq cell tail)))
                     (t (seq
                         (if (and (/= value 2) (= (nelisp_reader_p_label_replace_p
                                                  (heap-read-u64 header 8) value) 1))
                             (cons-set-cdr cell value) 0)
                         (setq more 0)))))
                (let* ((resolved (nelisp_reader_p_label_resolve tail pool)))
                  (seq (if (= tail resolved) 0 (cons-set-cdr cell resolved))
                       (setq more 0)))))))
         object)))

    (defun nelisp_reader_p_label_resolve (object pool)
      (let* ((tag (nl_val_tag object)))
        (if (or (= tag 7) (= tag 8) (= tag 12) (= tag 17))
            (let* ((header (nelisp_reader_p_slot pool 3))
                   ;; Record and byte-code slots can carry different word
                   ;; views of the same backing object. Use its payload
                   ;; address as the traversal key.
                   (key (if (= tag 7) object (nl_word_payload object)))
                   (value (nelisp_reader_p_label_get (heap-read-u64 header 8) key)))
              (cond
               ((or (= value 2) (= value 4)) object)
               ((/= value 0)
                ;; GNU substitutes inside the numbered object's own
                ;; subtree. A hash table can hide a different definition
                ;; from this walk, even if that definition needs a walk too.
                (if (= (nelisp_reader_p_label_replace_p
                        (heap-read-u64 header 8) value) 1)
                    value object))
               ((= tag 7)
                (seq (nelisp_reader_p_label_put header key 2)
                     (nelisp_reader_p_label_resolve_cons object pool)))
               (t (seq
                   (nelisp_reader_p_label_put header key 4)
                   (nelisp_reader_p_label_resolve_slots
                    object pool (if (= tag 8) (vector-len object) (record-slot-count object)) tag)
                   (nelisp_reader_p_label_put header key 2)
                   object))))
          object)))

    ;; ===========================================================
    ;; parse_at — lex one token at the current cursor + dispatch.
    ;; Writes the parsed Sexp into RESULT-SLOT.  Returns 1 on
    ;; success, -1 on error.  DEPTH is the current recursion depth
    ;; (= used to index SLOT-POOL for per-depth working slots).
    ;; ===========================================================

    (defun nelisp_reader_p_parse_at (str-ptr cursor-slot result-slot slot-pool depth)
      (let* ((w (nelisp_reader_p_parse_at_w str-ptr cursor-slot 0 slot-pool depth)))
        (if (= w (vw-exit)) -1
          (if (= w (vw-decline)) 2 (seq (nl_abi_word_to_rc w result-slot) 1)))))
    ;; Doc 215: produce the WORD directly; legacy callers retain their slot ABI.
    (defun nelisp_reader_p_parse_at_w (str-ptr cursor-slot _pad slot-pool depth)
      (nelisp_reader_p_dispatch_w
       str-ptr cursor-slot 0 slot-pool depth
       (nelisp_reader_p_lex_one
        str-ptr cursor-slot (nelisp_reader_p_slot slot-pool 1)
        (nelisp_reader_p_slot slot-pool 0)))) ; scratch-slot

    (defun nelisp_reader_p_dispatch (str-ptr cursor-slot result-slot slot-pool depth kind)
      (let* ((w (nelisp_reader_p_dispatch_w str-ptr cursor-slot 0 slot-pool depth kind)))
        (if (= w (vw-exit)) -1
          (if (= w (vw-decline)) 2 (seq (nl_abi_word_to_rc w result-slot) 1)))))
    ;; Doc 215: parsed values are WORDs throughout the recursive reader.
    (defun nelisp_reader_p_dispatch_w (str-ptr cursor-slot _pad slot-pool depth kind)
  (cond
   ((= (nelisp_reader_p_depth_ok_p slot-pool depth) 0)
    (nl_abi_fail (nelisp_reader_p_stash_excessive_nesting (nelisp_reader_p_max_depth) 0) 0))
   ((= kind -2) (nl_abi_fail (nelisp_reader_p_stash_raw_byte_unrepresentable) 0))
   ((= kind 1) (nelisp_reader_p_parse_list_step_w str-ptr cursor-slot 0 slot-pool depth))
   ((= kind 3) (nelisp_reader_p_parse_vector_w str-ptr cursor-slot 0 slot-pool depth 0))
   ((= kind 5) (nelisp_reader_p_wrap_w str-ptr cursor-slot 0 slot-pool depth 113))
   ((= kind 6) (nelisp_reader_p_wrap_w str-ptr cursor-slot 0 slot-pool depth 98))
   ((= kind 7) (nelisp_reader_p_wrap_w str-ptr cursor-slot 0 slot-pool depth 99))
   ((= kind 8) (nelisp_reader_p_wrap_w str-ptr cursor-slot 0 slot-pool depth 100))
   ((= kind 9) (nelisp_reader_p_wrap_w str-ptr cursor-slot 0 slot-pool depth 102))
   ((= kind 11) (nelisp_reader_p_parse_sharps_paren_w str-ptr cursor-slot 0 slot-pool depth 0))
   ((= kind 12)
    (let* ((context (nelisp_reader_p_slot slot-pool (nelisp_reader_p_pool_cap))))
      (if (= (heap-read-u64 context 16) 0)
          (nelisp_reader_p_parse_vector_w str-ptr cursor-slot 0 slot-pool depth 0)
        (nelisp_reader_p_parse_chartab_w str-ptr cursor-slot slot-pool depth context))))
   ((= kind 13) (nelisp_reader_p_parse_propertized_string_w str-ptr cursor-slot 0 slot-pool depth))
   ((= kind 14) (nelisp_reader_p_parse_bool_vector_w str-ptr cursor-slot 0 slot-pool depth))
   ((= kind 15) (nelisp_reader_p_parse_byte_code_w str-ptr cursor-slot 0 slot-pool depth))
   ((= kind 26) (nelisp_reader_p_parse_label_def_w str-ptr cursor-slot 0 slot-pool depth))
   ((= kind 27) (nelisp_reader_p_parse_label_ref_w 0 slot-pool depth))
   ((= kind 28) (heap-read-u64 (nelisp_reader_p_slot slot-pool (nelisp_reader_p_pool_cap)) 0))
   ((= kind 29)
    (let* ((object (alloc-bytes (vw-slot) 8)))
      (nelisp_reader_p_symbol_name_kind str-ptr (nelisp_reader_p_slot slot-pool 1))
      (if (= (nelisp_reader_p_make_uninterned_symbol object (nelisp_reader_p_slot slot-pool 1)) 1)
          object (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0))))
   ((>= kind 20)
    (seq (if (= kind 23)
             (nelisp_reader_p_symbol_name_kind str-ptr (nelisp_reader_p_slot slot-pool 1))
           0)
         (nelisp_reader_p_leaf_w kind 0 (nelisp_reader_p_slot slot-pool 1))))
   ((= kind 0) (vw-decline))
   (t (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0))))

    (defun nelisp_reader_p_parse_propertized_string (str-ptr cursor-slot result-slot slot-pool depth)
      (let* ((w (nelisp_reader_p_parse_propertized_string_w str-ptr cursor-slot 0 slot-pool depth)))
        (if (= w (vw-exit)) -1
          (if (= w (vw-decline)) 2 (seq (nl_abi_word_to_rc w result-slot) 1)))))
    ;; Doc 215: parsed values are WORDs throughout the recursive reader.
    (defun nelisp_reader_p_parse_propertized_string_w (str-ptr cursor-slot _pad slot-pool depth)
  (let* ((body (nelisp_reader_p_parse_list_step_w str-ptr cursor-slot 0 slot-pool (+ depth 1))))
    (if (and (and (/= body (vw-exit)) (/= body (vw-decline))) (= (nl_val_tag body) 7))
        (let* ((first (nl_cons_car_word body)))
          (if (or (= (nl_val_tag first) 5) (= (nl_val_tag first) 14))
              first (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0)))
      (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0))))

    ;; `#&LENGTH"BYTES"' bool-vector literals.  The prefix is validated
    ;; before recursive parsing so whitespace and signs cannot be accepted
    ;; between `#&' and LENGTH, or between LENGTH and the opening quote.
    (defun nelisp_reader_p_bv_string_tag_p (tag)
      (if (= tag 5) 1 (if (= tag 6) 1 (if (= tag 14) 1 (if (= tag 15) 1 0)))))

    (defun nelisp_reader_p_bv_str_ptr (s)
      (if (if (= (sexp-tag s) 6) 1 (if (= (sexp-tag s) 15) 1 0))
          (heap-read-u64 (heap-read-u64 s 8) 8)
        (heap-read-u64 s 16)))

    (defun nelisp_reader_p_bv_str_len (s)
      (if (if (= (sexp-tag s) 6) 1 (if (= (sexp-tag s) 15) 1 0))
          (heap-read-u64 (heap-read-u64 s 8) 16)
        (heap-read-u64 s 24)))

    (defun nelisp_reader_p_build_bool_vector (n-slot str-slot result-slot)
      (let* ((w (nelisp_reader_p_build_bool_vector_w n-slot str-slot 0)))
        (if (= w (vw-exit)) -1
          (if (= w (vw-decline)) 2 (seq (nl_abi_word_to_rc w result-slot) 1)))))
    ;; Doc 215: produce the WORD directly; legacy callers retain their slot ABI.
    (defun nelisp_reader_p_build_bool_vector_w (n-slot str-slot _pad)
      (if (= (nl_val_tag n-slot) 2)
	  (let* ((n (nl_word_payload n-slot))
		 (bytes (nelisp_reader_p_bv_str_len str-slot)))
            (if (and (>= n 0)
                     (= (nelisp_reader_p_bv_string_tag_p (heap-read-u64 str-slot 0)) 1)
                     (or (= bytes (nl_bv_bytelen n))
			 (and (> bytes 0) (= n (* (- bytes 1) 8)))))
		(nl_alloc_bool_vector_from_bytes_w
		 n (nelisp_reader_p_bv_str_ptr str-slot) 0)
              ;; GNU accepts only the exact packed byte count, plus the
              ;; historical extra byte when the length is a multiple of 8.
              ;; Fail without stashing so the caller can report #&... syntax.
              (vw-exit)))
	(vw-exit)))

    (defun nelisp_reader_p_bool_vector_prefix_p (str-ptr cursor-slot)
      (let* ((cursor (nl_word_payload cursor-slot)))
        (if (< cursor (str-len str-ptr))
            (nelisp_reader_p_is_digit (str-byte-at str-ptr cursor))
          0)))

    (defun nelisp_reader_p_bool_vector_digits_end (str-ptr i)
      (if (and (< i (str-len str-ptr))
               (= (nelisp_reader_p_is_digit (str-byte-at str-ptr i)) 1))
          (nelisp_reader_p_bool_vector_digits_end str-ptr (+ i 1))
        i))

    (defun nelisp_reader_p_parse_bool_vector (str-ptr cursor-slot result-slot slot-pool depth)
      (let* ((w (nelisp_reader_p_parse_bool_vector_w str-ptr cursor-slot 0 slot-pool depth)))
        (if (= w (vw-exit)) -1
          (if (= w (vw-decline)) 2 (seq (nl_abi_word_to_rc w result-slot) 1)))))
    ;; Doc 215: parsed values are WORDs throughout the recursive reader.
    (defun nelisp_reader_p_parse_bool_vector_w (str-ptr cursor-slot _pad slot-pool depth)
  (if (= (nelisp_reader_p_bool_vector_prefix_p str-ptr cursor-slot) 0)
      (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0)
    (let* ((digits-end (nelisp_reader_p_bool_vector_digits_end str-ptr (nl_word_payload cursor-slot))))
      (if (and (< digits-end (str-len str-ptr)) (= (str-byte-at str-ptr digits-end) 34))
          (let* ((n (nelisp_reader_p_parse_at_w str-ptr cursor-slot 0 slot-pool (+ depth 1))))
            (if (or (= n (vw-exit)) (= n (vw-decline))) (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0)
              (let* ((s (nelisp_reader_p_parse_at_w str-ptr cursor-slot 0 slot-pool (+ depth 1))))
                (if (or (= s (vw-exit)) (= s (vw-decline))) (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0)
                  (let* ((bv (nelisp_reader_p_build_bool_vector_w n s 0)))
                    (if (= bv (vw-exit))
                        (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0)
                      bv))))))
        (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0)))))

    ;; ===========================================================
    ;; Build a (HEAD INNER) quote wrapper at the current depth.
    ;; INNER is parsed into slot-pool car[d]; HEAD symbol into
    ;; slot-pool head[d]; tail (INNER . nil) into slot-pool cdr[d];
    ;; final cons into RESULT-SLOT.
    ;; ===========================================================

    (defun nelisp_reader_p_wrap (str-ptr cursor-slot result-slot slot-pool depth tag-byte)
      (let* ((w (nelisp_reader_p_wrap_w str-ptr cursor-slot 0 slot-pool depth tag-byte)))
        (if (= w (vw-exit)) -1
          (if (= w (vw-decline)) 2 (seq (nl_abi_word_to_rc w result-slot) 1)))))
    ;; Doc 215: produce the WORD directly; legacy callers retain their slot ABI.
    (defun nelisp_reader_p_wrap_w (str-ptr cursor-slot _pad slot-pool depth tag-byte)
  (let* ((inner (nelisp_reader_p_parse_at_w str-ptr cursor-slot 0 slot-pool (+ depth 1))))
    (if (or (= inner (vw-exit)) (= inner (vw-decline))) (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0)
      (let* ((head (alloc-bytes (vw-slot) 8)))
        (if (= (nelisp_reader_p_build_head_symbol head (nelisp_reader_p_slot slot-pool 0) tag-byte) 1)
            (nelisp_cons_construct_w head (nelisp_cons_construct_w inner (vw-nil) 0) 0)
          (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0))))))

    ;; ===========================================================
    ;; Parse a list body: peek the next token, dispatch.
    ;;
    ;; RParen     -> result-slot := Nil
    ;; Dot        -> parse one form into result-slot, expect RParen
    ;; otherwise  -> parse item; recurse for tail; cons-make-with-clone
    ;; ===========================================================

;; Iterative sequence reader shared by list bodies (MODE 0, terminator
    ;; RParen, dotted tail allowed) and vector bodies (MODE 1, terminator
    ;; RBracket).  The previous shape recursed once per ELEMENT (the tail was
    ;; parsed at depth+1 and consed on the way back), so a list of N items
    ;; cost 4*N pool slots, capped the readable list length by the pool size,
    ;; and forced callers to allocate pools proportional to the source size.
    ;; This version appends in place: the pool cost is 4 slots per NESTING
    ;; level only, and the work per element is O(1).
    ;;
    ;; Slots at DEPTH: head = list under construction (Nil until the first
    ;; element), spare = last cons, cdr = scratch cons, car = element.
    ;; The public entry points keep their historical (even) arities.
    (defun nelisp_reader_p_copy32 (to src)
      (seq (ptr-write-u64 to 0 (heap-read-u64 src 0))
           (ptr-write-u64 to 8 (heap-read-u64 src 8))
           (ptr-write-u64 to 16 (heap-read-u64 src 16))
           (ptr-write-u64 to 24 (heap-read-u64 src 24))
           0))

    (defun nelisp_reader_p_seq_link (head tail node _pad)
      (if (= (sexp-tag head) 0)
          (seq (nelisp_reader_p_copy32 head node)
               (nelisp_reader_p_copy32 tail node)
               0)
        (seq (cons-set-cdr tail node)
             (nelisp_reader_p_copy32 tail node)
             0)))

    (defun nelisp_reader_p_parse_seq (str-ptr cursor-slot result-slot slot-pool depth mode)
      (let* ((w (nelisp_reader_p_parse_seq_w str-ptr cursor-slot 0 slot-pool depth mode)))
        (if (= w (vw-exit)) -1
          (if (= w (vw-decline)) 2 (seq (nl_abi_word_to_rc w result-slot) 1)))))
    ;; Doc 215: produce the WORD directly; legacy callers retain their slot ABI.
    (defun nelisp_reader_p_parse_seq_w (str-ptr cursor-slot _pad slot-pool depth mode)
  (if (= (nelisp_reader_p_depth_ok_p slot-pool depth) 0)
      (nl_abi_fail (nelisp_reader_p_stash_excessive_nesting (nelisp_reader_p_max_depth) 0) 0)
    (seq (nelisp_reader_p_word_slot_set (nelisp_reader_p_slot slot-pool (nelisp_reader_p_head_idx depth)) (vw-nil))
         (nelisp_reader_p_seq_loop_w str-ptr cursor-slot 0 slot-pool depth mode))))

    (defun nelisp_reader_p_seq_loop (str-ptr cursor-slot result-slot slot-pool depth mode)
      (let* ((w (nelisp_reader_p_seq_loop_w str-ptr cursor-slot 0 slot-pool depth mode)))
        (if (= w (vw-exit)) -1
          (if (= w (vw-decline)) 2 (seq (nl_abi_word_to_rc w result-slot) 1)))))
    ;; Doc 215: produce the WORD directly; legacy callers retain their slot ABI.
    (defun nelisp_reader_p_seq_loop_w (str-ptr cursor-slot _pad slot-pool depth mode)
      (nelisp_reader_p_seq_dispatch_w
       str-ptr cursor-slot 0 slot-pool depth
       (+ (nelisp_reader_p_lex_one
           str-ptr cursor-slot (nelisp_reader_p_slot slot-pool 1)
           (nelisp_reader_p_slot slot-pool 0))
          (+ 100 (* 200 mode)))))

    (defun nelisp_reader_p_seq_dot (str-ptr cursor-slot result-slot slot-pool depth _pad)
      (let* ((w (nelisp_reader_p_seq_dot_w str-ptr cursor-slot 0 slot-pool depth _pad)))
        (if (= w (vw-exit)) -1
          (if (= w (vw-decline)) 2 (seq (nl_abi_word_to_rc w result-slot) 1)))))
    ;; Doc 215: parsed values are WORDs throughout the recursive reader.
    (defun nelisp_reader_p_seq_dot_w (str-ptr cursor-slot _pad slot-pool depth _pad2)
  (let* ((tail (nelisp_reader_p_parse_at_w str-ptr cursor-slot 0 slot-pool (+ depth 1))))
    (if (and (and (/= tail (vw-exit)) (/= tail (vw-decline)))
             (= (nelisp_reader_p_lex_one str-ptr cursor-slot (nelisp_reader_p_slot slot-pool 1)
                                         (nelisp_reader_p_slot slot-pool 0)) 2))
        (seq (cons-set-cdr (heap-read-u64 (nelisp_reader_p_slot slot-pool (nelisp_reader_p_spare_idx depth)) 0) tail)
             (heap-read-u64 (nelisp_reader_p_slot slot-pool (nelisp_reader_p_head_idx depth)) 0))
      (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0))))

    (defun nelisp_reader_p_seq_dispatch (str-ptr cursor-slot result-slot slot-pool depth km)
      (let* ((w (nelisp_reader_p_seq_dispatch_w str-ptr cursor-slot 0 slot-pool depth km)))
        (if (= w (vw-exit)) -1
          (if (= w (vw-decline)) 2 (seq (nl_abi_word_to_rc w result-slot) 1)))))
    ;; Doc 215: parsed values are WORDs throughout the recursive reader.
    (defun nelisp_reader_p_seq_dispatch_w (str-ptr cursor-slot _pad slot-pool depth km)
  (let* ((head-slot (nelisp_reader_p_slot slot-pool (nelisp_reader_p_head_idx depth)))
         (tail-slot (nelisp_reader_p_slot slot-pool (nelisp_reader_p_spare_idx depth))))
    (cond
     ((= km (if (>= km 200) 304 102)) (heap-read-u64 head-slot 0))
     ((= km 110)
      (if (= (sexp-tag head-slot) (vw-nil))
          (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0)
        (nelisp_reader_p_seq_dot_w str-ptr cursor-slot 0 slot-pool depth 0)))
     ((= (- km (if (>= km 200) 300 100)) -2)
      (nl_abi_fail (nelisp_reader_p_stash_raw_byte_unrepresentable) 0))
     ((or (< (- km (if (>= km 200) 300 100)) 1)
          (= (- km (if (>= km 200) 300 100)) 2)
          (= (- km (if (>= km 200) 300 100)) 4)
          (= (- km (if (>= km 200) 300 100)) 10))
      (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0))
     (t
      (let* ((item (nelisp_reader_p_dispatch_w str-ptr cursor-slot 0 slot-pool (+ depth 1)
                                               (- km (if (>= km 200) 300 100)))))
        (if (or (= item (vw-exit)) (= item (vw-decline))) (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0)
          (let* ((node (nelisp_cons_construct_w item (vw-nil) 0)))
            (if (= (sexp-tag head-slot) (vw-nil))
                (nelisp_reader_p_word_slot_set head-slot node)
              (cons-set-cdr (heap-read-u64 tail-slot 0) node))
            (nelisp_reader_p_word_slot_set tail-slot node)
            (nelisp_reader_p_seq_loop_w str-ptr cursor-slot 0 slot-pool depth (if (>= km 200) 1 0)))))))))

    ;; Parse a list body (the open paren is already consumed).
    (defun nelisp_reader_p_parse_list_step (str-ptr cursor-slot result-slot slot-pool depth)
      (let* ((w (nelisp_reader_p_parse_list_step_w str-ptr cursor-slot 0 slot-pool depth)))
        (if (= w (vw-exit)) -1
          (if (= w (vw-decline)) 2 (seq (nl_abi_word_to_rc w result-slot) 1)))))
    ;; Doc 215: produce the WORD directly; legacy callers retain their slot ABI.
    (defun nelisp_reader_p_parse_list_step_w (str-ptr cursor-slot _pad slot-pool depth)
      (nelisp_reader_p_parse_seq_w str-ptr cursor-slot 0 slot-pool depth 0))

    ;; ===========================================================
    ;; `#s(hash-table ... data (...))' reader literal support.
    ;;
    ;; Emacs prints hash tables as a special `#s(hash-table ... data
    ;; (KEY VAL ...))' record.  Vendor data files such as emoji-labels.el
    ;; use this inside a quoted defconst, so the parser must materialise
    ;; the runtime hash-table value directly instead of returning a
    ;; constructor form.
    ;;
    ;; Literal construction shares the native four-vector table storage.
    ;; ===========================================================

    (defun nelisp_reader_p_symbol_hash_table_p (sym)
      (if (= (nl_val_tag sym) 4)
          (if (and (= (str-len sym) 10)
                   (= (str-byte-at sym 0) 104)
                   (= (str-byte-at sym 1) 97)
                   (= (str-byte-at sym 2) 115)
                   (= (str-byte-at sym 3) 104)
                   (= (str-byte-at sym 4) 45)
                   (= (str-byte-at sym 5) 116)
                   (= (str-byte-at sym 6) 97)
                   (= (str-byte-at sym 7) 98)
                   (= (str-byte-at sym 8) 108)
                   (= (str-byte-at sym 9) 101))
              1
            0)
        0))

    (defun nelisp_reader_p_symbol_data_p (sym)
      (if (= (nl_val_tag sym) 4)
          (if (and (= (str-len sym) 4)
                   (= (str-byte-at sym 0) 100)
                   (= (str-byte-at sym 1) 97)
                   (= (str-byte-at sym 2) 116)
                   (= (str-byte-at sym 3) 97))
              1
            0)
        0))

    (defun nelisp_reader_p_symbol_test_p (sym)
      (if (= (nl_val_tag sym) 4)
          (if (and (= (str-len sym) 4)
                   (= (str-byte-at sym 0) 116)
                   (= (str-byte-at sym 1) 101)
                   (= (str-byte-at sym 2) 115)
                   (= (str-byte-at sym 3) 116))
              1
            0)
        0))

    (defun nelisp_reader_p_hash_table_body_p (body)
      (if (= (nl_val_tag body) 7)
          (nelisp_reader_p_symbol_hash_table_p
           (nl_cons_car_ptr body))
        0))

    (defun nelisp_reader_p_hash_plist_find_data (plist)
      ;; Doc 215: walk and return by WORD (nl_val_tag classifies a view
      ;; and a WORD alike); an immediate key is never the marker symbol.
      (if (= (nl_val_tag plist) 7)
          (let* ((key (nl_cons_car_word plist))
                 (rest (nl_cons_cdr_word plist)))
            (if (= (nl_val_tag rest) 7)
                (if (if (= (logand key 1) 0)
                        (= (nelisp_reader_p_symbol_data_p key) 1) 0)
                    (nl_cons_car_word rest)
                  (nelisp_reader_p_hash_plist_find_data
                   (nl_cons_cdr_word rest)))
              0))
        0))

    ;; `#s(hash-table test equal data (...))' -- the TEST decides how gethash
    ;; compares, so it has to reach the marker.  Reading it as `eql' made every
    ;; string key in a generated literal unfindable.
    (defun nelisp_reader_p_hash_plist_find_test (plist)
      ;; Doc 215: walk and return by WORD (nl_val_tag classifies a view
      ;; and a WORD alike); an immediate key is never the marker symbol.
      (if (= (nl_val_tag plist) 7)
          (let* ((key (nl_cons_car_word plist))
                 (rest (nl_cons_cdr_word plist)))
            (if (= (nl_val_tag rest) 7)
                (if (if (= (logand key 1) 0)
                        (= (nelisp_reader_p_symbol_test_p key) 1) 0)
                    (nl_cons_car_word rest)
                  (nelisp_reader_p_hash_plist_find_test
                   (nl_cons_cdr_word rest)))
              0))
        0))

    ;; A completed label can introduce a cycle into DATA before we get here.
    ;; Guard its alternating key/value spine before giving it to the inserter.
    (defun nelisp_reader_p_hash_pair_count (data n)
      (let* ((slow data) (fast data))
        (seq
         (while (and (/= fast 0) (/= fast (vw-nil)) (>= n 0))
           (if (= (nl_val_tag fast) 7)
               (let* ((rest (nl_cons_cdr_word fast)))
                 (if (= (nl_val_tag rest) 7)
                     (seq (setq fast (nl_cons_cdr_word rest))
                          (setq slow (nl_cons_cdr_word slow))
                          (setq n (if (= slow fast) -1 (+ n 1))))
                   (setq n -1)))
             (setq n -1)))
         n)))

    (defun nelisp_reader_p_list_nth_ptr (node n)
      ;; Doc 215: returns the element WORD (0 when the list is too short).
      (if (= (nl_val_tag node) 7)
          (if (= n 0)
              (nl_cons_car_word node)
            (nelisp_reader_p_list_nth_ptr (nl_cons_cdr_word node) (- n 1)))
        0))

    (defun nelisp_reader_p_hash_fill_table (data table pair-slot newhead-slot)
      ;; Use the runtime allocator/inserter: literals have the same four
      ;; vectors as tables created by make-hash-table, including empty ones.
      (while (= (nl_val_tag data) 7)
        (let ((rest (nl_cons_cdr_word data)))
          (if (= (nl_val_tag rest) 7)
              (seq (extern-call nl_ht_put_values_w (nl_cons_car_word data)
                                 (nl_cons_car_word rest) table 0)
                   (setq data (nl_cons_cdr_word rest)))
            (setq data (vw-nil))))) 1)

    (defun nelisp_reader_p_build_hash_table (body result-slot slot-pool depth)
      (let* ((w (nelisp_reader_p_build_hash_table_w body 0 slot-pool depth)))
        (if (= w (vw-exit)) -1
          (if (= w (vw-decline)) 2 (seq (nl_abi_word_to_rc w result-slot) 1)))))
    ;; Doc 215: parsed values are WORDs throughout the recursive reader.
    (defun nelisp_reader_p_build_hash_table_w (body _pad slot-pool _depth)
      (let* ((data (nelisp_reader_p_hash_plist_find_data (nl_cons_cdr_word body)))
             (test (nelisp_reader_p_hash_plist_find_test (nl_cons_cdr_word body)))
             (header (nelisp_reader_p_slot slot-pool 3))
             (labels (heap-read-u64 header 8)))
        (seq
         (if (= data 0) (setq data (nelisp_reader_p_list_nth_ptr body 4)) 0)
         (if (and (/= labels 0) (< (nelisp_reader_p_hash_pair_count data 0) 0))
             (vw-exit)
           (let* ((object (extern-call nl_ht_make_w 0)))
             (seq
              (if (= test 0) 0 (vector-slot-set (ptr-read-u64 (vw-addr vectorlike object) 8) 2 test))
              (if (and (/= labels 0) (> (sar (heap-read-u64 labels 24) 32) 0))
                  (ptr-write-u64 labels 16 (logior (heap-read-u64 labels 16) 2)) 0)
              (if (= data 0) 0
                (if (and (/= labels 0) (= (logand (heap-read-u64 labels 16) 1) 1))
                    ;; A completed cyclic object can be a hash key. Insert it
                    ;; after substitution so its hash reflects the final graph.
                    (let* ((jobs (heap-read-u64 header 24))
                           (job (nelisp_cons_construct_w object data 0)))
                      (ptr-write-u64 header 24
                                     (nelisp_cons_construct_w job (if (= jobs 0) (vw-nil) jobs) 0)))
                  (nelisp_reader_p_hash_fill_table data object 0 0)))
              object))))))

    (defun nelisp_reader_p_record_tag_p (tag)
      (let* ((kind (nl_val_tag tag)))
        (if (= kind 0) 1
          (if (= kind 4) 1 0))))

    (defun nelisp_reader_p_record_count (slots n)
      (let* ((kind (nl_val_tag slots)))
        (if (= kind 0)
            n
          (if (= kind 7)
              (nelisp_reader_p_record_count
               (nl_cons_cdr_word slots) (+ n 1))
            -1))))

    ;; Doc 215: RECORD-SLOT is the record under construction (in/out), not a result.
    (defun nelisp_reader_p_record_fill (slots idx record-slot)
      (let* ((kind (nl_val_tag slots)))
        (if (= kind 0)
            1
          (if (= kind 7)
              (and (record-slot-set record-slot idx
                                    (nl_cons_car_word slots))
                   (nelisp_reader_p_record_fill
                    (nl_cons_cdr_word slots) (+ idx 1) record-slot))
            0))))

    (defun nelisp_reader_p_build_record (body result-slot)
      (let* ((w (nelisp_reader_p_build_record_w body 0)))
        (if (= w (vw-exit)) -1
          (if (= w (vw-decline)) 2 (seq (nl_abi_word_to_rc w result-slot) 1)))))
    ;; Doc 215: parsed values are WORDs throughout the recursive reader.
    (defun nelisp_reader_p_build_record_w (body _pad)
  (if (= (nl_val_tag body) 7)
      (let* ((tag (nl_cons_car_word body)) (slots (nl_cons_cdr_word body))
             (count (nelisp_reader_p_record_count slots 0)))
        (if (and (= (nelisp_reader_p_record_tag_p tag) 1) (>= count 0))
            (let* ((object (alloc-bytes (vw-slot) 8)))
              (seq (record-make tag count object)
                   (nelisp_reader_p_record_fill slots 0 object) object))
          (nl_abi_fail -1 0)))
    (nl_abi_fail -1 0)))

    (defun nelisp_reader_p_parse_sharps_paren (str-ptr cursor-slot result-slot slot-pool depth _pad)
      (let* ((w (nelisp_reader_p_parse_sharps_paren_w str-ptr cursor-slot 0 slot-pool depth _pad)))
        (if (= w (vw-exit)) -1
          (if (= w (vw-decline)) 2 (seq (nl_abi_word_to_rc w result-slot) 1)))))
    ;; Doc 215: parsed values are WORDs throughout the recursive reader.
    (defun nelisp_reader_p_parse_sharps_paren_w (str-ptr cursor-slot _pad slot-pool depth _pad2)
  (let* ((body (nelisp_reader_p_parse_list_step_w str-ptr cursor-slot 0 slot-pool (+ depth 1))))
    (if (or (= body (vw-exit)) (= body (vw-decline))) (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0)
      (if (= (nelisp_reader_p_hash_table_body_p body) 1)
          (nelisp_reader_p_build_hash_table_w body 0 slot-pool depth)
        (nelisp_reader_p_build_record_w body 0)))))

    ;; ===========================================================
    ;; Vector body parser (= mirror of `parse_list_step' but with
    ;; RBracket (kind 4) as terminator instead of RParen (kind 2)).
    ;; Produces a cons-list at LIST-SLOT terminating in Nil.  Dot
    ;; tokens inside the body are an error (= `(cons . cdr)' shape
    ;; is meaningless inside `[...]').
    ;;
    ;; Arity 6 (even) — though this defun does NOT itself invoke
    ;; `vector-make' / `vector-slot-set' (those run in the outer
    ;; `parse_vector' driver), the trailing `_pad' arg keeps the
    ;; call-site rsp alignment uniform with the rest of the parser
    ;; family.
    ;; ===========================================================

    (defun nelisp_reader_p_parse_vector_step
        (str-ptr cursor-slot list-slot slot-pool depth _pad)
      (nelisp_reader_p_parse_seq
       str-ptr cursor-slot list-slot slot-pool depth 1))

    ;; ===========================================================
    ;; Cons-list length walker — raw NlConsBox* iteration via the
    ;; §101.B `cons-cdr-raw-from-box' op.  Identical shape to
    ;; `nelisp_length_cons_walk' in `nelisp-cc-length-cons.el'.
    ;; ===========================================================

    (defun nelisp_reader_p_cons_list_len_walk (cur-box-ptr n)
      (if (= cur-box-ptr 0)
          n
        (nelisp_reader_p_cons_list_len_walk
         (cons-cdr-raw-from-box cur-box-ptr)
         (+ n 1))))

    ;; ===========================================================
    ;; Fill the freshly-allocated Sexp::Vector at VEC-HANDLE from
    ;; the cons-list rooted at CONS-HANDLE.  Walks the list one
    ;; cell at a time via `nl_cons_car_ptr' / `nl_cons_cdr_ptr'
    ;; externs (Doc 120 §120.C narrow Rust helpers) to obtain
    ;; *const Sexp pointers into the inline car/cdr fields, then
    ;; uses `vector-slot-set' (§111.E) for refcount-safe writes.
    ;;
    ;; Arity 6 (even) — required because the body invokes the
    ;; static-emit `vector-slot-set' op (Doc 124 §124.F.diag SysV
    ;; AMD64 stack-alignment fix).
    ;; ===========================================================

    (defun nelisp_reader_p_fill_vec
        (cons-handle vec-handle i slot-pool depth _pad)
      (if (= (cons-null-p cons-handle) 1)
          1
        (and (vector-slot-set vec-handle i
                              (extern-call nl_cons_car_word cons-handle))
             (nelisp_reader_p_fill_vec
              (extern-call nl_cons_cdr_ptr cons-handle)
              vec-handle (+ i 1) slot-pool depth 0))))

    ;; ===========================================================
    ;; Top-level vector arm (= `p_dispatch' kind 3).  Three-step
    ;; pipeline:
    ;;
    ;;   1. Parse body items into a cons-list at car[d] (= the
    ;;      depth's primary working slot).  `parse_vector_step'
    ;;      recurses at depth+1 so per-element working slots don't
    ;;      collide with the accumulator.
    ;;
    ;;   2. Allocate `Sexp::Vector(N)' at result-slot via the
    ;;      Doc 115 §115.1 `vector-make' grammar op, where N is
    ;;      the length of the cons-list (= one raw box walk).
    ;;
    ;;   3. Fill vector slots [0, N) by re-walking the cons-list
    ;;      via `fill_vec' (= refcount-safe `vector-slot-set' per
    ;;      element).
    ;;
    ;; Arity 6 (even) for the static-emit alignment invariant.
    ;; ===========================================================

    (defun nelisp_reader_p_parse_vector (str-ptr cursor-slot result-slot slot-pool depth _pad)
      (let* ((w (nelisp_reader_p_parse_vector_w str-ptr cursor-slot 0 slot-pool depth _pad)))
        (if (= w (vw-exit)) -1
          (if (= w (vw-decline)) 2 (seq (nl_abi_word_to_rc w result-slot) 1)))))
    ;; Doc 215: parsed values are WORDs throughout the recursive reader.
    (defun nelisp_reader_p_parse_vector_w (str-ptr cursor-slot _pad slot-pool depth _pad2)
  (let* ((body (nelisp_reader_p_parse_seq_w str-ptr cursor-slot 0 slot-pool (+ depth 1) 1)))
    (if (or (= body (vw-exit)) (= body (vw-decline))) (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0)
      (let* ((n (nelisp_reader_p_record_count body 0)))
        (if (< n 0) (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0)
          (let* ((object (nl_w_vector_make n 0)) (cur body) (i 0))
            (while (= (nl_val_tag cur) 7)
              (vector-slot-set object i (nl_cons_car_word cur))
              (setq cur (nl_cons_cdr_word cur)) (setq i (+ i 1)))
            object))))))

    ;; The compiled loader has the library's typed topology available. Keep
    ;; depth and minimum in a temporary record until its parent slot is known.
    ;; Cache the converted node there when an ASCII slot and the tree share it.
    (defun nelisp_reader_p_chartab_raw_p (object brand)
      (if (= (nl_val_tag object) 12)
          (if (= (record-slot-count object) 2)
              (= (nl_record_type_word object) brand) 0)
        0))

    (defun nelisp_reader_p_chartab_node_w (raw-node level base brand)
      (let* ((raw (nl_record_slot_word raw-node 0))
             (depth (nl_vector_slot_word raw 0))
             (minimum (nl_vector_slot_word raw 1))
             (size (if (= level 1) 16 (if (= level 2) 32 128)))
             (span (if (= level 1) 4096 (if (= level 2) 128 1))))
        (if (and (<= level 3) (= (vector-len raw) (+ size 2))
                 (= depth (nl_imm_int level)) (= minimum (nl_imm_int base)))
            (let* ((cached (nl_record_slot_word raw-node 1)))
              (if (/= cached (vw-nil)) cached
                (let* ((slots (nelisp_reader_p_chartab_slots_w
                               raw 2 size level base span brand)))
                  (if (= slots (vw-exit)) (vw-exit)
                    (let* ((node (alloc-bytes (vw-slot) 8)))
                      (seq
                       (record-make brand 1 node)
                       (record-slot-set node 0 slots)
                       (record-slot-set raw-node 1 node)
                       (nl_word_canon node)))))))
          (vw-exit))))

    (defun nelisp_reader_p_chartab_slots_w (raw start size level base span brand)
      (let* ((result (nl_w_vector_make size 0)) (index 0) (ok 1))
        (seq
         (while (and (< index size) (= ok 1))
           (let* ((entry (nl_vector_slot_word raw (+ start index)))
                  (value (if (= (nelisp_reader_p_chartab_raw_p entry brand) 1)
                             (nelisp_reader_p_chartab_node_w
                              entry (+ level 1) (+ base (* index span)) brand)
                           entry)))
             (if (= value (vw-exit)) (setq ok 0)
               (seq (vector-slot-set result index value)
                    (setq index (+ index 1))))))
         (if (= ok 1) result (vw-exit)))))

    (defun nelisp_reader_p_chartab_node_child (node index brand)
      (if (= (nl_val_tag node) 12)
          (if (and (= (record-slot-count node) 1)
                   (= (nl_record_type_word node) brand))
              (nl_vector_slot_word (nl_record_slot_word node 0) index) node)
        node))

    (defun nelisp_reader_p_chartab_tag_w ()
      (let* ((buf (alloc-bytes 24 8)))
        (seq
         (ptr-write-u64 buf 0 8314596459537116461)
         (ptr-write-u64 buf 8 7022287688261198637)
         (ptr-write-u64 buf 16 6646882)
         (nl_alloc_symbol_w buf 19 0))))

    (defun nelisp_reader_p_chartab_owner_tag_w ()
      (let* ((buf (alloc-bytes (vw-slot) 8)))
        (seq
         (ptr-write-u64 buf 0 7521905776250678629)
         (ptr-write-u64 buf 8 7308324466015957601)
         (ptr-write-u64 buf 16 3274791404176354605)
         (ptr-write-u64 buf 24 435744240755)
         (nl_alloc_symbol_w buf 29 0))))

    (defun nelisp_reader_p_chartab_stale_w ()
      (let* ((buf (alloc-bytes (vw-slot) 8)))
        (seq
         (ptr-write-u64 buf 0 7521905776250678629)
         (ptr-write-u64 buf 8 7308324466015957601)
         (ptr-write-u64 buf 16 3271139870175866157)
         (ptr-write-u64 buf 24 126879364178290)
         (nl_alloc_symbol_w buf 30 0))))

    (defun nelisp_reader_p_chartab_finish_w (raw brand)
      (if (< (vector-len raw) 68) (vw-exit)
        (let* ((root (nelisp_reader_p_chartab_slots_w raw 4 64 0 0 65536 brand))
               (ascii (nl_vector_slot_word raw 3))
               (cache (if (= (nelisp_reader_p_chartab_raw_p ascii brand) 1)
                          (nelisp_reader_p_chartab_node_w ascii 3 0 brand) ascii)))
          (if (or (= root (vw-exit)) (= cache (vw-exit))) (vw-exit)
            (let* ((mirror (nl_w_vector_make 256 0))
                   (second (nelisp_reader_p_chartab_node_child
                            (nelisp_reader_p_chartab_node_child
                             (nl_vector_slot_word root 0) 0 brand)
                            1 brand))
                   (extra (nl_w_vector_make (- (vector-len raw) 68) 0))
                   (table (nl_w_vector_make 8 0))
                   (owner (alloc-bytes (vw-slot) 8))
                   (index 0))
              (seq
               (while (< index 128)
                 (seq
                  (vector-slot-set mirror index
                                   (nelisp_reader_p_chartab_node_child cache index brand))
                  (vector-slot-set mirror (+ index 128)
                                   (nelisp_reader_p_chartab_node_child second index brand))
                  (setq index (+ index 1))))
               (setq index 68)
               (while (< index (vector-len raw))
                 (seq (vector-slot-set extra (- index 68) (nl_vector_slot_word raw index))
                      (setq index (+ index 1))))
               (record-make (nelisp_reader_p_chartab_owner_tag_w) 3 owner)
               (record-slot-set owner 0 root)
               (record-slot-set owner 1 cache)
               (record-slot-set owner 2 (nl_imm_int 2))
               (vector-slot-set table 0 (nelisp_reader_p_chartab_tag_w))
               (vector-slot-set table 1 (nl_vector_slot_word raw 2))
               (vector-slot-set table 2 (nl_vector_slot_word raw 0))
               (vector-slot-set table 3 (nl_vector_slot_word raw 1))
               (vector-slot-set table 4 mirror)
               (vector-slot-set table 5 (nelisp_reader_p_chartab_stale_w))
               (vector-slot-set table 6 extra)
               (vector-slot-set table 7 owner)
               table))))))

    ;; A subtable's serialized depth fixes its vector size. Fill it directly
    ;; instead of building and re-walking a temporary list of all its slots.
    ;; Sparse GNU tables contain long runs of ordinary nil tokens.
    (defun nelisp_reader_p_chartab_subvector_w (src cursor pool depth)
      (let* ((level (+ depth 1))
             (item-depth (+ level 1)))
        (if (= (nelisp_reader_p_depth_ok_p pool level) 0) (vw-exit)
          (let* ((first (nelisp_reader_p_parse_at_w src cursor 0 pool item-depth))
                 (size (cond ((= first (nl_imm_int 1)) 18)
                             ((= first (nl_imm_int 2)) 34)
                             ((= first (nl_imm_int 3)) 130)
                             (t 0))))
            (if (= size 0) (vw-exit)
              (let* ((values (nl_w_vector_make size 0))
                     (data (str-data-ptr src))
                     (limit (str-len src))
                     (at (sexp-int-unwrap cursor))
                     (index 1) (ok 1))
                (seq
                 (nelisp_reader_p_word_slot_set
                  (nelisp_reader_p_slot pool (nelisp_reader_p_head_idx level)) values)
                 (vector-slot-set values 0 first)
                 (while (and (= ok 1) (< index size))
                   (seq
                    (setq at (nelisp_reader_skip_ws_p data at limit))
                    (if (and (< (+ at 3) limit)
                             (= (ptr-byte-at data at) 110)
                             (= (ptr-byte-at data (+ at 1)) 105)
                             (= (ptr-byte-at data (+ at 2)) 108)
                             (= (nelisp_reader_is_atom_term
                                 (ptr-byte-at data (+ at 3))) 1))
                        (setq at (+ at 3))
                      (seq
                       (sexp-int-make cursor at)
                       (let* ((item (nelisp_reader_p_parse_at_w
                                     src cursor 0 pool item-depth)))
                         (if (or (= item (vw-exit)) (= item (vw-decline)))
                             (setq ok 0)
                           (vector-slot-set values index item)))
                       (setq at (sexp-int-unwrap cursor))))
                    (setq index (+ index 1))))
                 (setq at (nelisp_reader_skip_ws_p data at limit))
                 (if (and (= ok 1) (< at limit) (= (ptr-byte-at data at) 93))
                     (seq (sexp-int-make cursor (+ at 1)) values)
                   (vw-exit)))))))))

    (defun nelisp_reader_p_parse_chartab_w (src cursor pool depth context)
      (let* ((end (heap-sexp-payload cursor))
             (nested (heap-read-u64 context 8))
             (sub (= (str-byte-at src (- end 3)) 94))
             (brand (if (= nested 0)
                        (nl_lct_brand_lookup (heap-read-u64 context 16))
                      (nl_lct_brand_word (heap-read-u64 context 16)))))
        (if (or (and (= sub 1) (= nested 0))
                (= brand (vw-exit)) (= brand (vw-decline))
                (/= (nl_val_tag brand) 16))
            (nl_abi_fail (nelisp_reader_p_fail_syntax src) 0)
          (seq
           (ptr-write-u64 context 8 (+ nested 1))
           (let* ((raw (if (= sub 1)
                           (nelisp_reader_p_chartab_subvector_w src cursor pool depth)
                         (nelisp_reader_p_parse_vector_w src cursor 0 pool depth 0))))
             (seq
              (ptr-write-u64 context 8 nested)
              (if (or (= raw (vw-exit)) (= raw (vw-decline))) (vw-exit)
                (let* ((value
                        (if (= sub 1)
                            (if (< (vector-len raw) 2) (vw-exit)
                              (let* ((node (alloc-bytes (vw-slot) 8)))
                                (seq (record-make brand 2 node)
                                     (record-slot-set node 0 raw)
                                     (record-slot-set node 1 3)
                                     (nl_word_canon node))))
                          (nelisp_reader_p_chartab_finish_w raw brand))))
                  (if (= value (vw-exit))
                      (nl_abi_fail (nelisp_reader_p_fail_syntax src) 0)
                    value)))))))))

    ;; ===========================================================
    ;; Compiled-function literal (`#[ARGDESC CODE CONSTANTS DEPTH ...]').
    ;; A generic record is allocated and filled while still tag 12, then
    ;; retagged 17 exactly as `bf_make_byte_code' does. This keeps the true
    ;; callable representation instead of returning an ordinary vector.
    ;; ===========================================================

    (defun nelisp_reader_p_byte_code_valid_p (vec _pool)
      (let ((count (vector-len vec)))
        (if (or (< count 4) (> count 6))
            0
          (let* ((arglist (nl_vector_slot_word vec 0))
                 (arg-tag (nl_val_tag arglist))
                 (code-tag (nl_val_tag (nl_vector_slot_word vec 1)))
                 (constants-tag (nl_val_tag (nl_vector_slot_word vec 2)))
                 (depth (nl_vector_slot_word vec 3))
                 (depth-value (if (= (nl_val_tag depth) 2)
                                  (nl_word_payload depth) -1))
                 (min-fixnum ,(nelisp-value-width-constant lp64 :fixnum-min))
                 (max-fixnum ,(nelisp-value-width-constant lp64 :fixnum-max)))
            ;; GNU lread.c accepts at most six closure slots. Its ARGLIST may
            ;; be nil, a fixnum, or any cons; a boolean or other object is
            ;; invalid.
            (if (and (or (= arg-tag 0) (= arg-tag 7)
                         (and (= arg-tag 2)
                              (>= (nl_word_payload arglist) min-fixnum)
                              (<= (nl_word_payload arglist) max-fixnum)))
                   ;; This runtime has no distinct interpreted-function
                   ;; representation. GNU accepts cons CODE as a lazy or
                   ;; interpreted closure, but it must not be mislabeled 17.
                   (or (= code-tag 5) (= code-tag 6)
                       (= code-tag 14) (= code-tag 15))
                   (= constants-tag 8)
                   (= (nl_val_tag depth) 2)
                   (>= depth-value 0)
                   (<= depth-value max-fixnum))
                1
              0)))))

    (defun nelisp_reader_p_fill_byte_code (vec record i n)
      (if (>= i n)
          1
        (and (record-slot-set record i (nl_vector_slot_word vec i))
             (nelisp_reader_p_fill_byte_code vec record (+ i 1) n))))

    (defun nelisp_reader_p_parse_byte_code (str-ptr cursor-slot result-slot slot-pool depth)
      (let* ((w (nelisp_reader_p_parse_byte_code_w str-ptr cursor-slot 0 slot-pool depth)))
        (if (= w (vw-exit)) -1
          (if (= w (vw-decline)) 2 (seq (nl_abi_word_to_rc w result-slot) 1)))))
    ;; Doc 215: parsed values are WORDs throughout the recursive reader.
    (defun nelisp_reader_p_parse_byte_code_w (str-ptr cursor-slot _pad slot-pool depth)
  (let* ((vec (nelisp_reader_p_parse_vector_w str-ptr cursor-slot 0 slot-pool depth 0)))
    (if (and (and (/= vec (vw-exit)) (/= vec (vw-decline))) (= (nelisp_reader_p_byte_code_valid_p vec slot-pool) 1))
        (let* ((body (nl_alloc_record_uninit (nl_vector_slot_word vec 0) (vector-len vec)))
               (object (vw-ref vectorlike body)))
          (seq (nelisp_reader_p_fill_byte_code vec object 0 (vector-len vec))
               (ptr-write-u64 body 0 (+ 17 (* (vector-len vec) 256)))
               object))
      (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0))))

    ;; ===========================================================
    ;; Top-level entry — start at depth 0.
    ;; ===========================================================

    (defun nelisp_reader_parse_one
        (str-ptr cursor-slot result-slot slot-pool depth)
      (nelisp_reader_parse_one_with_context
       str-ptr cursor-slot result-slot slot-pool depth 0))

    (defun nelisp_reader_parse_one_with_load_file_name
        (str-ptr cursor-slot result-slot slot-pool depth load-file-name-slot)
      (nelisp_reader_parse_one_with_context
       str-ptr cursor-slot result-slot slot-pool depth load-file-name-slot))
    ;; Doc 215: produce the WORD directly; legacy callers retain their slot ABI.
    (defun nelisp_reader_parse_one_with_load_file_name_w
        (str-ptr cursor-slot load-env slot-pool depth load-file-name-word)
      (nelisp_reader_parse_one_with_context_w
       str-ptr cursor-slot load-env slot-pool depth load-file-name-word))

    (defun nelisp_reader_parse_one_with_context
        (str-ptr cursor-slot result-slot slot-pool depth context-slot)
      ;; The physical compatibility entry owns a copy, including boxed atoms.
      ;; It can outlive CONTEXT-SLOT when #$ becomes a container child. The
      ;; recursive reader has no evaluation/collection safepoint.
      (let* ((context-word (if (= context-slot 0) 3 (alloc-bytes (vw-slot) 8))))
        (seq
         (if (/= context-slot 0) (nl_sexp_clone_into context-slot context-word) 0)
         (let* ((w (nelisp_reader_parse_one_with_context_w
                    str-ptr cursor-slot 0 slot-pool depth context-word)))
           (if (= w (vw-exit)) -1
             (if (= w (vw-decline)) 2 (seq (nl_abi_word_to_rc w result-slot) 1)))))))
    ;; Doc 215: parsed values are WORDs throughout the recursive reader.
    (defun nelisp_reader_parse_one_with_context_w (str-ptr cursor-slot load-env slot-pool depth context-word)
  (let* ((pool-cap (nelisp_reader_p_pool_cap)) (parse-cap (- pool-cap 1)) (w (vw-exit))
         (context-pool-slot (nelisp_reader_p_slot slot-pool parse-cap)))
    (if (< pool-cap 16) (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0)
      (seq
       (nelisp_reader_p_word_slot_set context-pool-slot (if (= context-word 0) (vw-nil) context-word))
       ;; Keep the optional loader environment and literal nesting counter
       ;; beside the filename word. Neither survives this parse.
       (ptr-write-u64 context-pool-slot 8 0)
       (ptr-write-u64 context-pool-slot 16 load-env)
       (ptr-write-u64 268436448 0 parse-cap)
       (ptr-write-u64 (nelisp_reader_p_slot slot-pool 3) 0 0)
       (ptr-write-u64 (nelisp_reader_p_slot slot-pool 3) 8 0)
       (ptr-write-u64 (nelisp_reader_p_slot slot-pool 3) 16 0)
       (ptr-write-u64 (nelisp_reader_p_slot slot-pool 3) 24 0)
       (nelisp_reader_p_init_scratch (nelisp_reader_p_slot slot-pool 0))
       (setq w (nelisp_reader_p_parse_at_w str-ptr cursor-slot 0 slot-pool depth))
       (let* ((header (nelisp_reader_p_slot slot-pool 3))
              (table (heap-read-u64 header 8)))
         (if (= table 0) 0
           (seq
            (if (and (/= w (vw-exit)) (/= w (vw-decline)))
                (let* ((order 1)
                       (limit (logand (heap-read-u64 table 24) 4294967295))
                       (jobs (heap-read-u64 header 24)))
                  (seq
                   ;; Walk roots in lexical order, so a later definition
                   ;; cannot visit a shared subtree before its original
                   ;; definition. Include roots hidden inside hash tables.
                   (if (= (logand (heap-read-u64 table 16) 1) 1)
                       (while (<= order limit)
                         (let* ((root (nelisp_reader_p_label_get
                                       (heap-read-u64 header 8) (+ (* order 4) 3))))
                           (seq
                            (if (= root 0) 0 (nelisp_reader_p_label_resolve root slot-pool))
                            (setq order (+ order 1))))) 0)
                   (while (and (/= jobs 0) (/= jobs (vw-nil)))
                     (let* ((job (nl_cons_car_word jobs))
                            (data (nl_cons_cdr_word job)))
                       (if (< (nelisp_reader_p_hash_pair_count data 0) 0)
                           (seq (setq w (nl_abi_fail (nelisp_reader_p_fail_syntax str-ptr) 0))
                                (setq jobs (vw-nil)))
                         (seq (nelisp_reader_p_hash_fill_table data (nl_cons_car_word job) 0 0)
                              (setq jobs (nl_cons_cdr_word jobs)))))))) 0)
            (setq table (heap-read-u64 header 8))
            (dealloc-bytes table (+ 32 (* 16 (+ (heap-read-u64 table 8) 1))) 8))))
       (ptr-write-u64 context-pool-slot 8 0)
       (ptr-write-u64 context-pool-slot 16 0)
       (nelisp_reader_p_clear_used slot-pool parse-cap)
       (ptr-write-u64 268436448 0 pool-cap) w)))))

  "AOT source for Doc 116 §116.B pure-elisp Reader parser.

Implements the recursive-descent parser in `reader/parser.rs' as a
collection of mutually-recursive tail-call helpers + one public
entry `nelisp_reader_parse_one'.  Consumes the §116.A lexer's
token stream via `extern-call nelisp_reader_lex_one' and produces
Sexp values via the §101 / §111 / §122 grammar primitives.

Kinds dispatched: 0 EOF, 1 LParen, 2 RParen, 3 LBracket, 5 Quote,
6 Backquote, 7 Comma, 8 CommaAt, 9 FunctionQuote, 10 Dot, 11
SharpsParen, 12 CharTableBracket, 13 PropertizedString, 20 Int,
21 Float, 22 Str, 23 Sym, 24 Char, 25 RadixInt, 26 LabelDef,
27 LabelRef and 28 `#$' (dynamic `load-file-name' supplied by the
context-aware entry point).
Kind 3 LBracket drives the vector parser (Doc 116 §116.B+ —
`parse_vector_step' + `parse_vector' + `fill_vec' +
`cons_list_len_walk').  Kind 11 materialises Emacs hash-table reader
literals in the `#s(hash-table ... data (...))' shape used by generated
vendor data files; other record literals still surface as parse errors.
Kind 12 constructs typed char-tables for compiled file loads.  Other
reader clients still receive a plain vector and may choose a fallback.
Doc 122 §122.G unlocks kind 21 Float by routing the payload bytes
through the `nl_str_to_float' extern (= `str::parse::<f64>()' with
direct `Sexp::Float' write into RESULT-SLOT).

All cons-cell construction uses `cons-make-with-clone' (Doc 120.E)
so NlConsBoxRef refcounts are bumped at write time.  The Rust
wrapper can therefore drop the slot-pool and stale result-slot
normally — no deep_clone pass and no mem::forget are required.

Slot-pool layout (= safe Rust wrapper allocates a raw slot buffer):
  slot 0          SCRATCH MutStr (drained between lex calls).
  slot 1          PAYLOAD slot   (lexer's text Sexp::Str output).
  slot 2          CONST-NIL      (forever Sexp::Nil; cdr source for
                                  tail of single-form quote wraps).
  slot 3          read-label table pointer and deepest used depth.
  slots 4+4d..7+4d  per-depth working slots: car/cdr/head/spare.")

(provide 'nelisp-cc-reader-parser)

;;; nelisp-cc-reader-parser.el ends here
