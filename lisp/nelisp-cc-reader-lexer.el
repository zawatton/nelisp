;;; nelisp-cc-reader-lexer.el --- Doc 116 §116.A pure-elisp Reader lexer  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This file is not part of GNU Emacs.

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Doc 116 §116.A — pure-elisp AOT implementation of the
;; tokenizer state machine in `build-tool/src/reader/lexer.rs'
;; (~885 LOC Rust → ~400 LOC elisp source).  The classical Lisp
;; self-host milestone: NeLisp's boot path is the pure-elisp
;; reader (Doc 126.B) — no Rust-side reader code in the production
;; eval-boot loop.
;;
;; ABI shape (= one token per call; caller drives the loop):
;;
;;   nelisp_reader_lex_one(STR-PTR, CURSOR, PAYLOAD-SLOT,
;;                         CURSOR-OUT-SLOT, SCRATCH-MUTSTR-SLOT) -> i64
;;
;; Returns an i64 token kind code:
;;
;;   0   EOF                  payload untouched
;;   1   LParen   `('
;;   2   RParen   `)'
;;   3   LBracket `['
;;   4   RBracket `]'
;;   5   Quote    `''
;;   6   Backquote `\`'
;;   7   Comma    `,'
;;   8   CommaAt  `,@'
;;   9   FunctionQuote `#''
;;   10  Dot      `.'
;;   11  SharpsParen `#s('
;;   12  CharTableBracket `#^[' / `#^^['
;;   13  PropertizedString `#('
;;   14  BoolVectorSharp `#&'
;;   20  Int                   payload = Sexp::Str of digit text
;;   21  Float                 payload = Sexp::Str of text
;;   22  Str                   payload = Sexp::Str of resolved body
;;   23  Sym                   payload = Sexp::Str of symbol name
;;   24  Char     `?X' / `?\X'    payload = Sexp::Str of body bytes
;;                                (after the leading `?'; parser decodes)
;;   25  RadixInt `#x..'/`#o..'/  payload = Sexp::Str of base byte
;;                `#b..'           (`x'/`o'/`b'/`X'/`O'/`B') + digit text
;;   26  LabelDef `#N='             payload = label fixnum
;;   27  LabelRef `#N#'             payload = label fixnum
;;   -1  Error / unexpected
;;
;; The Rust safe wrapper in `lib.rs::elisp_cc_spike::reader_lex_one'
;; maps (kind, payload) -> the `(KIND-SYMBOL . PAYLOAD)' Sexp::Cons
;; that the §116.B parser will consume.
;;
;; CURSOR is a byte offset into STR-PTR's UTF-8 payload.  CURSOR-OUT-
;; SLOT receives `Sexp::Int(next-cursor)' via `sexp-int-make'.
;; SCRATCH-MUTSTR-SLOT is a caller-owned `Sexp::MutStr' (= the
;; caller must `mut-str-make-empty(slot, CAP)' it before calling).
;; Caller should reset the MutStr between calls (= a fresh
;; `mut-str-make-empty' is the safest pattern given clone-not-move
;; finalize semantics).
;;
;; Scope discipline:
;;   - Lexer ONLY.  Parser is §116.B.  Top-level wrapper is §116.C.
;;   - Token kinds covered: lparen / rparen / lbracket / rbracket /
;;     quote / backquote / comma / comma-at / function-quote / dot /
;;     sharps-paren / char-table bracket / int / float / str / sym / char /
;;     radix-int / eof.
;;   - String escapes: \\n, \\t, \\r, \\f, \\v, \\e, \\a, \\b, \\d,
;;     \\s, \\\\, \\\"; line continuation `\\<SP>' / `\\<LF>';
;;     any other `\\X' drops the backslash + pushes X (= Doc 51
;;     Phase 3-A''-1 Emacs reader compat).
;;   - Char literals `?X' / `?\\C-a' / `?\\M-X' covered (Doc 116 §116.B+).
;;     Payload is the raw body bytes (after the `?'); parser-side decoder
;;     in `nelisp-cc-reader-parser.el' handles the escape + Meta-modifier
;;     reduction.  Bare `?' (followed by whitespace / EOF) still lexes
;;     as the 1-char symbol `?'.
;;   - Escaped symbol bytes `\"' / `\(' / `foo\ bar' covered by dropping
;;     the backslash and admitting the escaped byte into the atom payload.
;;   - Radix integers `#x10' / `#o17' / `#b1010' covered (Doc 116 §116.B+).
;;     Payload first byte = base marker (`x'/`o'/`b'); remaining bytes =
;;     the digit text (incl. optional `+'/`-' sign).  Parser converts.
;;   - Byte-code `#[..]' literal is tokenized for the GNU tag-17
;;     constructor in the parser.
;;
;; Side-effect sequencing pattern (= no `(seq ...)' in value form):
;;   The AOT grammar's `seq' is statement-only; defun bodies
;;   are value-producing expressions.  To compose "do side effect
;;   E, then return value V" we use the `nelisp_reader_prog2 E V'
;;   helper which evaluates both args left-to-right (= argument
;;   evaluation order is fixed by the SysV ABI marshalling phase)
;;   and returns its second arg.  AOT's `mut-str-push-byte' /
;;   `sexp-int-make' / `mut-str-finalize' all return a value (i64
;;   sentinel or slot pointer); we ignore it via `prog2'.
;;
;; ABI deps satisfied:
;;   §101.C  `str-len' + `str-byte-at'   source byte iteration.
;;   §100.B  `sexp-int-make'             cursor output via Sexp::Int.
;;   §122.B  `mut-str-push-byte' /       atom + string text
;;           `mut-str-finalize'          accumulation -> Sexp::Str.
;;   §100/§115 arith + logical           byte-class checks, cursor
;;                                       arithmetic, atom classifier.
;;   §111/§99 recursive defun ABI         every helper tail-calls.

;;; Code:

(defconst nelisp-cc-reader-lexer--source
  '(seq

    ;; ===========================================================
    ;; Side-effect sequencer.  `(nelisp_reader_prog2 EFFECT VAL)'
    ;; evaluates both args left-to-right (= arg eval order is the
    ;; SysV ABI marshal phase, well-defined), returns VAL.  Used
    ;; throughout the lexer to thread `mut-str-push-byte' /
    ;; `sexp-int-make' / `mut-str-finalize' side effects through
    ;; value-producing recursive tail calls without needing a
    ;; `seq' statement form (= AOT reserves `seq' for
    ;; top-level / statement context only).
    ;; ===========================================================

    (defun nelisp_reader_prog2 (_eff val) val)

    ;; ===========================================================
    ;; Char-class predicates.  All return i64 1 on hit, 0 on miss.
    ;; ===========================================================

    (defun nelisp_reader_is_ws (b)
      ;; Whitespace: SP (32), TAB (9), LF (10), CR (13), VT (11),
      ;; FF (12).
      (cond
       ((= b 32) 1)
       ((= b 9) 1)
       ((= b 10) 1)
       ((= b 13) 1)
       ((= b 11) 1)
       ((= b 12) 1)
       (t 0)))

    (defun nelisp_reader_is_digit (b)
      ;; ASCII digit 0..9 (0x30..0x39).
      (if (>= b 48)
          (if (<= b 57) 1 0)
        0))

    (defun nelisp_reader_is_oct_digit (b)
      (if (>= b 48) (if (<= b 55) 1 0) 0))

    (defun nelisp_reader_hex_digit_value (b)
      (cond
       ((>= b 48)
        (if (<= b 57)
            (- b 48)
          (if (>= b 65)
              (if (<= b 70)
                  (+ (- b 65) 10)
                (if (>= b 97)
                    (if (<= b 102) (+ (- b 97) 10) -1)
                  -1))
            -1)))
       (t -1)))

    (defun nelisp_reader_is_atom_term (b)
      ;; Atom terminators: whitespace + ( ) [ ] ' ` , ; " #
      (cond
       ((= b 35) 1)
       ((= b 40) 1)
       ((= b 41) 1)
       ((= b 91) 1)
       ((= b 93) 1)
       ((= b 39) 1)
       ((= b 96) 1)
       ((= b 44) 1)
       ((= b 59) 1)
       ((= b 34) 1)
       (t (nelisp_reader_is_ws b))))

    ;; ===========================================================
    ;; Whitespace + comment skip.  Tail-recursive; returns the
    ;; new cursor where neither whitespace nor a `;'-comment line
    ;; stands.
    ;; ===========================================================

    ;; lread.c ends a token at NO-BREAK SPACE as at a space (bytes C2 A0).
    (defun nelisp_reader_nbsp_p (dp cursor n)
      (if (= (ptr-byte-at dp cursor) 194)
          (if (< (+ cursor 1) n)
              (if (= (ptr-byte-at dp (+ cursor 1)) 160) 1 0)
            0)
        0))

    (defun nelisp_reader_skip_comment (str-ptr cursor n)
      (nelisp_reader_skip_comment_p (vw-known-string-data str-ptr) cursor n))

    (defun nelisp_reader_skip_comment_p (dp cursor n)
      ;; Comment runs to LF (10) or EOF.
      (if (>= cursor n)
          cursor
        (if (= (ptr-byte-at dp cursor) 10)
            cursor
          (nelisp_reader_skip_comment_p dp (+ cursor 1) n))))

    (defun nelisp_reader_skip_ws (str-ptr cursor n)
      (nelisp_reader_skip_ws_p (vw-known-string-data str-ptr) cursor n))

    (defun nelisp_reader_skip_ws_p (dp cursor n)
      (if (>= cursor n)
          cursor
        (if (= (nelisp_reader_is_ws (ptr-byte-at dp cursor)) 1)
            (nelisp_reader_skip_ws_p dp (+ cursor 1) n)
          (if (= (if (>= (ptr-byte-at dp cursor) 128)
                     (nelisp_reader_nbsp_p dp cursor n) 0) 1)
              (nelisp_reader_skip_ws_p dp (+ cursor 2) n)
          (if (= (ptr-byte-at dp cursor) 59)
              (nelisp_reader_skip_ws_p
               dp
               (nelisp_reader_skip_comment_p dp cursor n)
               n)
            ;; `#@N': the byte compiler's lazy docstring marker in .elc
            ;; files, skipped like whitespace (GNU lread.c read0, case '@').
            (if (if (= (ptr-byte-at dp cursor) 35)
                    (if (< (+ cursor 1) n) (= (ptr-byte-at dp (+ cursor 1)) 64) 0)
                  0)
                (nelisp_reader_skip_ws_p
                 dp (nelisp_reader_skip_lazy_p dp (+ cursor 2) n) n)
              cursor))))))

    ;; CURSOR is just after `#@'.  GNU reads the decimal count, consumes the
    ;; first non-digit as part of a positive count and skips the rest of the
    ;; count's bytes from a file stream; a count of 0 leaves that byte
    ;; unread; `#@00' skips to the end of the stream.  (A string stream --
    ;; `read-from-string' -- is left to the prelude reader, which scans to
    ;; the unit separator as GNU does there: `bf_read_one_native_compatible_p'
    ;; declines any text holding `#@'.)
    (defun nelisp_reader_skip_lazy_p (dp cursor n)
      (let* ((at cursor) (count 0) (digits 0) (go 1) (eof 0))
        (seq
         (while (= go 1)
           (if (>= at n) (setq go 0)
             (let* ((b (ptr-byte-at dp at)))
               (if (if (>= b 48) (<= b 57) 0)
                   (seq (setq count (if (> count n) count (+ (* count 10) (- b 48))))
                        (setq digits (+ digits 1))
                        (setq at (+ at 1))
                        (if (if (= digits 2) (= count 0) 0)
                            (seq (setq eof 1) (setq go 0))
                          0))
                 (setq go 0)))))
         (if (= eof 1) n
           (if (> count 0)
               (if (> (+ at count) n) n (+ at count))
             at)))))

    ;; ===========================================================
    ;; Atom scanner: push bytes from STR-PTR[CURSOR..] into SCRATCH
    ;; until an atom-terminator is reached.  Returns the post-atom
    ;; cursor (= the first non-atom byte, or N at EOF).
    ;; ===========================================================

    (defun nelisp_reader_scan_atom (str-ptr cursor n scratch)
      (nelisp_reader_scan_atom_p (vw-known-string-data str-ptr) cursor n scratch))

    (defun nelisp_reader_scan_atom_p (dp cursor n scratch)
      (if (>= cursor n)
          cursor
        (if (= (ptr-byte-at dp cursor) 92)
            (nelisp_reader_scan_atom_escape_p
             dp cursor n scratch)
          (if (or (= (nelisp_reader_is_atom_term (ptr-byte-at dp cursor)) 1)
                  (if (>= (ptr-byte-at dp cursor) 128)
                      (= (nelisp_reader_nbsp_p dp cursor n) 1) 0))
              cursor
            (nelisp_reader_prog2
             (mut-str-push-byte scratch (ptr-byte-at dp cursor))
             (nelisp_reader_scan_atom_p dp (+ cursor 1) n scratch))))))

    (defun nelisp_reader_scan_atom_escape (str-ptr cursor n scratch)
      (nelisp_reader_scan_atom_escape_p (vw-known-string-data str-ptr) cursor n scratch))

    (defun nelisp_reader_scan_atom_escape_p (dp cursor n scratch)
      ;; Emacs Lisp symbol escape: `\X' contributes X to the symbol name,
      ;; even when X would normally terminate an atom (space, quote, paren).
      ;; A trailing bare backslash is kept as a literal backslash.
      (if (>= (+ cursor 1) n)
          (nelisp_reader_prog2
           (mut-str-push-byte scratch (ptr-byte-at dp cursor))
           (+ cursor 1))
        (nelisp_reader_prog2
         (mut-str-push-byte scratch (ptr-byte-at dp (+ cursor 1)))
         (nelisp_reader_scan_atom_p dp (+ cursor 2) n scratch))))

    ;; ===========================================================
    ;; Atom classification (= re-scan the source byte range).
    ;;
    ;; CLASS state encoded as i64:
    ;;   bit 0  has `.'              (-> Float candidate)
    ;;   bit 1  has `e' or `E'       (-> Float candidate)
    ;;   bit 2  non-numeric byte seen (-> force Sym)
    ;;   bit 3  saw an ASCII digit   (-> required for Int/Float)
    ;;
    ;; Final mapping:
    ;;   sym-bit (bit 2) set        -> 23 (Sym)
    ;;   saw-digit (bit 3) NOT set  -> 23 (Sym) — bare `+', `-', `.'
    ;;                                  symbols (= no digits seen).
    ;;   has-dot or has-e (bit 0|1) -> 21 (Float)
    ;;   else                       -> 20 (Int)
    ;; ===========================================================

    ;; agent-host census (2026-09, "void-variable 0.0e+NaN"): Emacs's float
    ;; reader also accepts exactly `e+INF' and `e+NaN' as an exponent body
    ;; (case-sensitive INF/NaN, `+' only -- never `-' -- and nothing may
    ;; follow), producing +/-Infinity and a NaN respectively.  Measured
    ;; against host Emacs 31.1: `1.0e+INF'/`1.0E+INF'/`-1.0e+INF'/
    ;; `0.0e+NaN' all float; `1.0e+inf' (lowercase), `1.0e-INF' (minus),
    ;; `1.0e+INFx' (trailing byte) and `1e2e+INF' (a second exponent marker
    ;; already forces Sym) are all symbols.  START..END is the byte range
    ;; immediately after a just-consumed `e+'/`E+'; true iff it is exactly
    ;; the 3 bytes "INF" or "NaN".
    (defun nelisp_reader_exp_special_suffix_p (str-ptr start end)
      (if (= (- end start) 3)
          (let* ((b0 (vw-known-string-byte-at str-ptr start))
                 (b1 (vw-known-string-byte-at str-ptr (+ start 1)))
                 (b2 (vw-known-string-byte-at str-ptr (+ start 2))))
            (cond
             ((and (= b0 73) (= b1 78) (= b2 70)) 1)   ; "INF"
             ((and (= b0 78) (= b1 97) (= b2 78)) 1)   ; "NaN"
             (t 0)))
        0))

    ;; The same test over a hoisted data pointer, for the classify loop.
    (defun nelisp_reader_exp_special_suffix_dp (dp start end)
      (if (= (- end start) 3)
          (let* ((b0 (ptr-byte-at dp start))
                 (b1 (ptr-byte-at dp (+ start 1)))
                 (b2 (ptr-byte-at dp (+ start 2))))
            (cond
             ((and (= b0 73) (= b1 78) (= b2 70)) 1)   ; "INF"
             ((and (= b0 78) (= b1 97) (= b2 78)) 1)   ; "NaN"
             (t 0)))
        0))

    (defun nelisp_reader_classify_step (str-ptr i end class)
      (nelisp_reader_classify_step_p (vw-known-string-data str-ptr) i end class))

    (defun nelisp_reader_classify_step_p (dp i end class)
      (if (>= i end)
          (cond
           ;; Non-numeric byte seen -> force Sym.
           ((= (logand class 4) 4) 23)
           ;; No digits seen -> bare sign / dot / sign-only-with-non-digit
           ;; -> Sym.  Without this, `(+ x y)' lexes as Int "+".
           ((= (logand class 8) 0) 23)
           ;; Last byte was `e'/`E' (bit 4 still set) -> an exponent marker
           ;; with no exponent after it.  `12e' is a symbol on a host.
           ((= (logand class 16) 16) 23)
           ;; A trailing dot with no fraction and no exponent (`1.', `-1.') is
           ;; GNU's integer spelling: the digits are the value and the dot is
           ;; dropped by the integer conversion.
           ((and (= (logand class 3) 1)
                 (= (ptr-byte-at dp (- i 1)) 46))
            20)
           ;; Has dot OR exponent -> Float.
           ((> (logand class 3) 0) 21)
           ;; Otherwise -> Int.
           (t 20))
        (cond
         ;; Bit 4 tracks "last byte was e/E" for valid exponent-sign detection.
         ;; All transitions other than e/E clear it; e/E sets bits 1 AND 4.
         ;; Digit: set saw-digit (bit 3), clear last-was-e (bit 4).
         ((= (nelisp_reader_is_digit (ptr-byte-at dp i)) 1)
          (nelisp_reader_classify_step_p dp (+ i 1) end
                                       (logior (logand class 15) 8)))
         ;; `.': set dot (bit 0), clear last-was-e.  A SECOND dot, or a dot
         ;; after an exponent, matches neither integer nor float syntax, so
         ;; the token is a symbol -- `(read "7.1.4")' answers the symbol
         ;; 7.1.4 on a host, consuming all five characters.  Without this the
         ;; token lexed as a float, the parser errored on it, and the caller
         ;; read that as end of input: `src/nelisp-cc-arm64.el' stopped
         ;; loading at its `:phase '7.1.4' and `load' still returned t.
         ((= (ptr-byte-at dp i) 46)
          (if (> (logand class 3) 0)
              (nelisp_reader_classify_step_p dp (+ i 1) end
                                           (logior (logand class 15) 5))
            (nelisp_reader_classify_step_p dp (+ i 1) end
                                         (logior (logand class 15) 1))))
         ;; `e' / `E': set has-e (bit 1) AND last-was-e (bit 4).  A SECOND
         ;; exponent marker is not number syntax -- `1e2e3' is a symbol on a
         ;; host -- so it forces sym (bit 2) the way a second dot does.
         ((= (ptr-byte-at dp i) 101)
          (if (= (logand class 2) 2)
              (nelisp_reader_classify_step_p dp (+ i 1) end
                                           (logior class 22))
            (nelisp_reader_classify_step_p dp (+ i 1) end
                                         (logior class 18))))
         ((= (ptr-byte-at dp i) 69)
          (if (= (logand class 2) 2)
              (nelisp_reader_classify_step_p dp (+ i 1) end
                                           (logior class 22))
            (nelisp_reader_classify_step_p dp (+ i 1) end
                                         (logior class 18))))
         ;; `+'/`-': sign after digit (bit 3 set) AND not just-after-e
         ;; (bit 4 clear) forces sym (`1+' / `1-' lex as symbols, not
         ;; `Int(1)' + dropped sign).  Otherwise (start, after e/E)
         ;; tolerated.  Clear bit 4 in both branches.
         ;;
         ;; `+' right after `e'/`E' (bit 4 set) is also the ONE place an
         ;; `INF'/`NaN' exponent body can start (`e-INF' is a symbol on a
         ;; host -- only `+' is ever valid there) -- peek the rest of the
         ;; token and, when it is exactly "INF" or "NaN" with nothing
         ;; trailing, classify Float immediately.  Guarded on bit 2 (sym
         ;; not already forced): a second exponent marker earlier in the
         ;; token (`1e2e+INF') already set it, and that token stays Sym,
         ;; matching a host, exactly like the pre-existing dot/e checks
         ;; above this one.
         ((= (ptr-byte-at dp i) 43)
          (if (= (logand class 8) 8)
              (if (= (logand class 16) 0)
                  (nelisp_reader_classify_step_p dp (+ i 1) end
                                               (logior (logand class 15) 4))
                (if (and (= (logand class 4) 0)
                         (= (nelisp_reader_exp_special_suffix_dp
                             dp (+ i 1) end) 1))
                    21
                  (nelisp_reader_classify_step_p dp (+ i 1) end
                                               (logand class 15))))
            (nelisp_reader_classify_step_p dp (+ i 1) end
                                         (logand class 15))))
         ((= (ptr-byte-at dp i) 45)
          (if (= (logand class 8) 8)
              (if (= (logand class 16) 0)
                  (nelisp_reader_classify_step_p dp (+ i 1) end
                                               (logior (logand class 15) 4))
                (nelisp_reader_classify_step_p dp (+ i 1) end
                                             (logand class 15)))
            (nelisp_reader_classify_step_p dp (+ i 1) end
                                         (logand class 15))))
         ;; Anything else: force sym, clear last-was-e.
         (t
          (nelisp_reader_classify_step_p dp (+ i 1) end
                                       (logior (logand class 15) 4))))))

    (defun nelisp_reader_classify_first_p (b)
      ;; 1 if BYTE starts a numeric atom (digit / `+'/`-' / `.').
      (cond
       ((= (nelisp_reader_is_digit b) 1) 1)
       ((= b 43) 1)
       ((= b 45) 1)
       ((= b 46) 1)
       (t 0)))

    (defun nelisp_reader_classify_atom (str-ptr start end)
      ;; Lone `.' is handled by the caller before reaching here.
      ;; If the first byte isn't a numeric-starter, force sym.
      (if (>= start end)
          23
        (if (= (nelisp_reader_classify_first_p
                (vw-known-string-byte-at str-ptr start)) 1)
            (nelisp_reader_classify_step str-ptr start end 0)
          23)))

    ;; ===========================================================
    ;; Char literal body scanner (post-`?').  CURSOR points at the
    ;; first byte AFTER `?'.  Pushes the body bytes into SCRATCH +
    ;; returns the post-body cursor.  Two shapes:
    ;;
    ;;   `?X'       — one UTF-8 codepoint X (any non-`\\').
    ;;   `?\\X...'  — backslash-prefixed sequence; consume the `\\'
    ;;                + ALL subsequent non-atom-terminator bytes
    ;;                (= covers `\\C-a' / `\\M-a' / `\\xff' / `\\(' /
    ;;                `\\\\' etc.).  The parser-side decoder will then
    ;;                walk the captured body to compute the codepoint.
    ;;
    ;; Side effect: SCRATCH receives the raw body bytes (no `?').
    ;; Returns: post-body cursor (= first byte AFTER the literal), or
    ;; -1 if the body is empty (= EOF right after `?').
    ;; ===========================================================

    (defun nelisp_reader_char_body_tail (str-ptr cursor n scratch)
      ;; Inside a `?\\...' body — keep pushing while bytes are NOT
      ;; atom terminators.  Differs from `scan_atom' in that we have
      ;; already accepted the leading `\\' + escape char and continue
      ;; greedily; for `?\\C-a' this walks `C', `-', `a'.
      (if (>= cursor n)
          cursor
        ;; A modifier target can itself be escaped.  Consume the backslash
        ;; and its target together even when that target (`[' in `?\C-\[')
        ;; is normally an atom terminator.
        (if (= (vw-known-string-byte-at str-ptr cursor) 92)
            (if (>= (+ cursor 1) n)
                cursor
              (nelisp_reader_prog2
               (mut-str-push-byte scratch 92)
               (nelisp_reader_prog2
                (mut-str-push-byte scratch
                                   (vw-known-string-byte-at str-ptr (+ cursor 1)))
                (nelisp_reader_char_body_tail
                 str-ptr (+ cursor 2) n scratch))))
          (if (= (nelisp_reader_is_atom_term (vw-known-string-byte-at str-ptr cursor)) 1)
              cursor
            (nelisp_reader_prog2
             (mut-str-push-byte scratch (vw-known-string-byte-at str-ptr cursor))
             (nelisp_reader_char_body_tail
              str-ptr (+ cursor 1) n scratch))))))

    (defun nelisp_reader_utf8_width (b)
      ;; Return the UTF-8 byte width for leading byte B.  Invalid leading
      ;; bytes fall back to one byte so the reader still advances.
      (if (< b 128)
          1
        (if (>= b 240)
            (if (<= b 247) 4 1)
          (if (>= b 224)
              (if (<= b 239) 3 1)
            (if (>= b 192)
                (if (<= b 223) 2 1)
              1)))))

    (defun nelisp_reader_push_plain_char_bytes
        (str-ptr cursor n scratch width pushed)
      (if (>= pushed width)
          (+ cursor pushed)
        (if (>= (+ cursor pushed) n)
            -1
          (nelisp_reader_prog2
           (mut-str-push-byte scratch
                              (vw-known-string-byte-at str-ptr (+ cursor pushed)))
           (nelisp_reader_push_plain_char_bytes
            str-ptr cursor n scratch width (+ pushed 1))))))

    ;; R2: one byte-cursor escape scanner for the load reader's character and
    ;; string paths. Packed result = NEXT*2^32 + CODE, bit 31 marks a raw byte.
    ;; Negative results decline malformed syntax; read-from-string then uses
    ;; its Lisp reference reader, retaining GNU's precise condition family.
    (defun nelisp_reader_escape_pack (next code raw)
      (+ (* next 4294967296) (+ code (* raw 2147483648))))
    (defun nelisp_reader_escape_digits (src at n radix cap exact value count)
      (if (or (>= at n) (>= count cap)
              (< (nelisp_reader_hex_digit_value (vw-known-string-byte-at src at)) 0)
              (>= (nelisp_reader_hex_digit_value (vw-known-string-byte-at src at)) radix))
          (if (or (= count 0) (and (= exact 1) (< count cap))) -1
            (nelisp_reader_escape_pack at value 0))
        (let ((next (+ (* value radix)
                       (nelisp_reader_hex_digit_value (vw-known-string-byte-at src at)))))
          (if (> next 4194303) -1
            (nelisp_reader_escape_digits
             src (+ at 1) n radix cap exact next (+ count 1))))))
    ;; An octal escape starts with FIRST and may consume two more digits.
    ;; GNU's byte compiler emits these for byte-code strings, so keep the
    ;; bounded walk out of the general radix and overflow decoder.
    (defun nelisp_reader_escape_octal (src at n first)
      (let* ((data (vw-known-string-data src))
             (next (+ at 1))
             (limit (if (< (+ at 3) n) (+ at 3) n))
             (value (- first 48)))
        (seq
         (while (and (< next limit)
                     (= (logand (- (ptr-byte-at data next) 48) -8) 0))
           (seq (setq value (+ (* value 8) (- (ptr-byte-at data next) 48)))
                (setq next (+ next 1))))
         (nelisp_reader_escape_pack
          next value (if (and (>= value 128) (<= value 255)) 1 0)))))
    (defun nelisp_reader_escape_numeric (src at n selector)
      (let* ((start (+ at 1))
             (packed
              (cond
               ((= selector 120)
                (nelisp_reader_escape_digits src start n 16 n 0 0 0))
               ((or (= selector 117) (= selector 85))
                (nelisp_reader_escape_digits
                 src start n 16 (if (= selector 117) 4 8) 1 0 0))
               ((= selector 78)
                (if (and (< (+ at 4) n)
                         (= (vw-known-string-byte-at src (+ at 1)) 123)
                         (= (vw-known-string-byte-at src (+ at 2)) 85)
                         (= (vw-known-string-byte-at src (+ at 3)) 43))
                    (nelisp_reader_escape_digits src (+ at 4) n 16 n 0 0 0)
                  -1))
               (t -1))))
        (if (< packed 0) -1
          (let* ((next (/ packed 4294967296))
                 (code (logand packed 2147483647)))
            (if (and (or (= selector 117) (= selector 85) (= selector 78))
                     (> code 1114111)) -1
              (if (= selector 78)
                  ;; GNU rejects a surrogate named by \N{U+XXXX}
                  ;; (`character_name_to_code'); the interpreted reader
                  ;; then signals its error.
                  (if (and (< next n) (= (vw-known-string-byte-at src next) 125)
                           (or (< code 55296) (> code 57343)))
                      (nelisp_reader_escape_pack (+ next 1) code 0)
                    -1)
                (nelisp_reader_escape_pack
                 next code
                 (if (and (>= code 128) (<= code 255)
                          (= selector 120) (< (- next start) 3))
                     1 0))))))))
    (defun nelisp_reader_escape_plain (src at n)
      (let* ((b (vw-known-string-byte-at src at)) (width (nelisp_reader_utf8_width b)))
        (if (> (+ at width) n) -1
          (nelisp_reader_escape_pack
           (+ at width)
           (cond
            ((= width 1) b)
            ((= width 2)
             (+ (* (logand b 31) 64) (logand (vw-known-string-byte-at src (+ at 1)) 63)))
            ((= width 3)
             (+ (* (logand b 15) 4096)
                (+ (* (logand (vw-known-string-byte-at src (+ at 1)) 63) 64)
                   (logand (vw-known-string-byte-at src (+ at 2)) 63))))
            (t (+ (* (logand b 7) 262144)
                  (+ (* (logand (vw-known-string-byte-at src (+ at 1)) 63) 4096)
                     (+ (* (logand (vw-known-string-byte-at src (+ at 2)) 63) 64)
                        (logand (vw-known-string-byte-at src (+ at 3)) 63))))))
           0))))
    (defun nelisp_reader_escape_base (src at n escaped)
      (let ((b (vw-known-string-byte-at src at)))
        ;; `\' before a multibyte character is that character (GNU
        ;; `read_char_escape' default arm): `?\‘' is #x2018, not its lead byte.
        (if (or (= escaped 0) (>= b 128)) (nelisp_reader_escape_plain src at n)
          (if (and (>= b 48) (<= b 55))
              (nelisp_reader_escape_octal src at n b)
            (if (or (= b 120) (= b 117) (= b 85) (= b 78))
                (nelisp_reader_escape_numeric src at n b)
            ;; `?\<newline>' is an error in GNU (`read_char_escape'), also as
            ;; the target of a modifier prefix; decline it to the interpreted
            ;; reader.  A string's own `\<newline>' never gets here.
            (if (= b 10) -1
              (nelisp_reader_escape_pack
               (+ at 1)
               (cond ((= b 97) 7) ((= b 98) 8) ((= b 100) 127)
                     ((= b 101) 27) ((= b 102) 12) ((= b 110) 10)
                     ((= b 114) 13) ((= b 115) 32) ((= b 116) 9)
                     ((= b 118) 11) (t b)) 0)))))))
    (defun nelisp_reader_escape_resolve (packed mods control mode)
      (if (< packed 0) -1
        (let* ((next (/ packed 4294967296))
               (chr (logand packed 2147483647))
               (raw (if (= (logand packed 2147483648) 0) 0 1)))
          (seq
           (while (> control 0)
             (seq
              (cond
               ((= chr 63) (setq chr 127))
               ((or (and (>= chr 64) (<= chr 95))
                    (and (>= chr 97) (<= chr 122)))
                (setq chr (logand chr 31)))
               (t (setq mods (logior mods 67108864))))
              (setq control (- control 1))))
           (if (= mode 0)
               (nelisp_reader_escape_pack next (logior chr mods) 0)
             (if (and (or (= raw 1) (>= chr 128)) (> mods 0)) -1
               (seq
                (if (and (= mods 67108864) (= chr 32))
                    (seq (setq chr 0) (setq mods 0)) 0)
                (if (= (logand mods 33554432) 0) 0
                  (cond
                   ((and (>= chr 65) (<= chr 90))
                    (setq mods (- mods 33554432)))
                   ((and (>= chr 97) (<= chr 122))
                    (seq (setq chr (- chr 32)) (setq mods (- mods 33554432))))))
                (if (= (logand mods 134217728) 0) 0
                  (seq (setq mods (- mods 134217728))
                       (setq chr (logior chr 128)) (setq raw 1)))
                (if (> mods 0) -1
                  (nelisp_reader_escape_pack next chr raw)))))))))
    (defun nelisp_reader_escape_scan (src at n escaped mods control mode)
      (if (>= at n) -1
        (let ((b (vw-known-string-byte-at src at)))
          (if (and (= escaped 1)
                   (or (= b 77) (= b 83) (= b 72) (= b 65) (= b 67)
                       (= b 94)
                       (and (= b 115) (< (+ at 1) n)
                            (= (vw-known-string-byte-at src (+ at 1)) 45))))
              (if (and (/= b 94)
                       (or (>= (+ at 1) n) (/= (vw-known-string-byte-at src (+ at 1)) 45)))
                  -1
                (let* ((next (+ at (if (= b 94) 1 2)))
                       (ctrl (if (or (= b 67) (= b 94)) 1 0))
                       (bit (cond ((= b 77) 134217728) ((= b 83) 33554432)
                                  ((= b 72) 16777216) ((= b 65) 4194304)
                                  ((= b 115) 8388608) (t 0))))
                  (if (>= next n) -1
                    (if (= (vw-known-string-byte-at src next) 92)
                        (nelisp_reader_escape_scan
                         src (+ next 1) n 1 (logior mods bit) (+ control ctrl) mode)
                      (nelisp_reader_escape_scan
                       src next n 0 (logior mods bit) (+ control ctrl) mode)))))
            (nelisp_reader_escape_resolve
             (nelisp_reader_escape_base src at n escaped) mods control mode)))))

    ;; The string push helpers answer NEXT, the cursor after what they
    ;; consumed, or a negative error.  They must not re-enter the body
    ;; scanner: it is a loop, so a literal of any length runs in one frame.
    (defun nelisp_reader_string_push_code (next scratch code raw)
      ;; A raw-byte character (from 4194176) is its byte, as in GNU: the
      ;; string stays unibyte unless something else makes it multibyte.
      (if (or (= raw 1) (>= code 4194176))
          (nelisp_reader_string_push_raw_byte
           next scratch (if (= raw 1) code (- code 4194048)))
        (if (< code 128)
            (nelisp_reader_prog2 (mut-str-push-byte scratch code) next)
          (if (= (nelisp_reader_scratch_to_multibyte scratch) 0) -2
            (seq
             (cond
              ((< code 2048)
               (seq (mut-str-push-byte scratch (+ 192 (/ code 64)))
                    (mut-str-push-byte scratch (+ 128 (logand code 63)))))
              ((< code 65536)
               (seq (mut-str-push-byte scratch (+ 224 (/ code 4096)))
                    (mut-str-push-byte scratch (+ 128 (logand (/ code 64) 63)))
                    (mut-str-push-byte scratch (+ 128 (logand code 63)))))
              ((< code 2097152)
               (seq (mut-str-push-byte scratch (+ 240 (/ code 262144)))
                    (mut-str-push-byte scratch (+ 128 (logand (/ code 4096) 63)))
                    (mut-str-push-byte scratch (+ 128 (logand (/ code 64) 63)))
                    (mut-str-push-byte scratch (+ 128 (logand code 63)))))
              ;; Beyond the four-byte range: F8 and four tails.
              (t (seq (mut-str-push-byte scratch 248)
                      (mut-str-push-byte scratch (+ 128 (logand (/ code 262144) 63)))
                      (mut-str-push-byte scratch (+ 128 (logand (/ code 4096) 63)))
                      (mut-str-push-byte scratch (+ 128 (logand (/ code 64) 63)))
                      (mut-str-push-byte scratch (+ 128 (logand code 63))))))
             next)))))

    ;; What may follow a character literal, as in GNU `read_char_literal':
    ;; any byte up to 32 (controls and space), or one of
    ;; " ' ; ( ) [ ] # ? ` , .  This is wider than `nelisp_reader_is_atom_term'
    ;; (`?a?b', `?a.b' and `?a#' are valid).
    (defun nelisp_reader_is_char_delim (b)
      (if (<= b 32) 1
        (if (or (= b 35) (= b 63) (= b 46)) 1
          (nelisp_reader_is_atom_term b))))

    (defun nelisp_reader_char_body (str-ptr cursor n scratch)
      (if (>= cursor n) -1
        ;; `? ' and `?<TAB>' are 32 and 9 whatever follows: GNU accepts the
        ;; "single space" syntax of `(list ? x)', and rx writes `(? blank)'.
        (if (or (= (vw-known-string-byte-at str-ptr cursor) 32)
                (= (vw-known-string-byte-at str-ptr cursor) 9))
            (nelisp_reader_prog2
             (mut-str-push-byte scratch (vw-known-string-byte-at str-ptr cursor))
             (+ cursor 1))
        (let* ((escaped (if (= (vw-known-string-byte-at str-ptr cursor) 92) 1 0))
               (packed (nelisp_reader_escape_scan
                        str-ptr (+ cursor escaped) n escaped 0 0 0)))
          (if (< packed 0) -1
            (let ((end (/ packed 4294967296)) (at cursor))
              (if (and (< end n)
                       (= (nelisp_reader_is_char_delim (vw-known-string-byte-at str-ptr end)) 0))
                  -1
                (seq
                 (while (< at end)
                   (seq (mut-str-push-byte scratch (vw-known-string-byte-at str-ptr at))
                        (setq at (+ at 1))))
                 end))))))))

    (defun nelisp_reader_lex_char_finalize
        (end-or-err payload-slot cursor-out-slot scratch)
      (if (< end-or-err 0)
          (nelisp_reader_prog2
           (sexp-int-make cursor-out-slot 0)
           -1)
        (nelisp_reader_prog2
         (sexp-int-make cursor-out-slot end-or-err)
         (nelisp_reader_prog2
          (mut-str-finalize scratch payload-slot)
          24))))

    (defun nelisp_reader_lex_char
        (str-ptr cursor n payload-slot cursor-out-slot scratch)
      ;; CURSOR points at the byte AFTER the leading `?'.
      (nelisp_reader_lex_char_finalize
       (nelisp_reader_char_body str-ptr cursor n scratch)
       payload-slot cursor-out-slot scratch))

    ;; ===========================================================
    ;; Radix-int body scanner.  CURSOR points at the first byte AFTER
    ;; the radix marker (= `#x' / `#X' / `#o' / `#O' / `#b' / `#B').
    ;; BASE-BYTE is the lowercase marker (`x'/`o'/`b') — pushed FIRST
    ;; into SCRATCH so the parser can dispatch on radix without
    ;; re-reading the source.  Then push every non-atom-terminator
    ;; byte (sign, digits, `_' separators).
    ;; ===========================================================

    (defun nelisp_reader_radix_body
        (str-ptr cursor n scratch)
      (if (>= cursor n)
          cursor
        (if (= (nelisp_reader_is_atom_term (vw-known-string-byte-at str-ptr cursor)) 1)
            cursor
          (nelisp_reader_prog2
           (mut-str-push-byte scratch (vw-known-string-byte-at str-ptr cursor))
           (nelisp_reader_radix_body str-ptr (+ cursor 1) n scratch)))))

    (defun nelisp_reader_lex_radix
        (str-ptr cursor n payload-slot cursor-out-slot scratch)
      ;; CURSOR points at the first DIGIT byte (= post `#x'/`#o'/`#b').
      ;; The caller has ALREADY pushed the lowercase base marker
      ;; (`x'/`o'/`b') onto SCRATCH before calling.  Body bytes follow.
      (nelisp_reader_lex_radix_finalize
       (nelisp_reader_radix_body str-ptr cursor n scratch)
       payload-slot cursor-out-slot scratch))

    (defun nelisp_reader_lex_radix_finalize
        (end payload-slot cursor-out-slot scratch)
      (nelisp_reader_prog2
       (sexp-int-make cursor-out-slot end)
       (nelisp_reader_prog2
        (mut-str-finalize scratch payload-slot)
        25)))

    ;; `#N=' / `#N#'.  CURSOR points at the first decimal digit.  Preserve
    ;; just the digits as payload; the parser owns scope and resolution.
    (defun nelisp_reader_lex_label
        (str-ptr cursor n payload-slot cursor-out-slot _scratch)
      (let* ((label 0) (digit 0) (byte 0))
        (seq
         (while (and (< cursor n)
                     (= (nelisp_reader_is_digit (vw-known-string-byte-at str-ptr cursor)) 1)
                     (>= label 0))
           (seq
            (setq digit (- (vw-known-string-byte-at str-ptr cursor) 48))
            (setq label (if (or (> label 230584300921369395)
                                (and (= label 230584300921369395) (> digit 1)))
                            -1
                          (+ (* label 10) digit)))
            (setq cursor (+ cursor 1))))
         (setq byte (if (< cursor n) (vw-known-string-byte-at str-ptr cursor) 0))
         (if (and (>= label 0) (or (= byte 61) (= byte 35)))
             (seq (ptr-write-u64 payload-slot 0 2)
                  (ptr-write-u64 payload-slot 8 label)
                  (nelisp_reader_emit_single cursor-out-slot cursor
                    (if (= byte 61) 26 27)))
           (nelisp_reader_emit_error cursor-out-slot cursor)))))

    ;; ===========================================================
    ;; String literal scanner.  Caller has already consumed `"'.
    ;; Returns: i64 next-cursor (= byte AFTER closing `"') on
    ;; success, or -1 on unterminated.  Side effect: pushes
    ;; resolved bytes into SCRATCH.
    ;; ===========================================================

    ;; Scan from the end: `nelisp_reader_string_push_raw_byte' asks once per
    ;; raw byte, and the latest high byte is then close to the end.
    (defun nelisp_reader_scratch_has_high_loop (data i)
      (if (< i 0)
          0
        (if (>= (nl_bytes_byte_at data i) 128)
            1
          (nelisp_reader_scratch_has_high_loop data (- i 1)))))

    (defun nelisp_reader_scratch_has_high_p (scratch)
      (nelisp_reader_scratch_has_high_loop
       (str-bytes-ptr scratch) (- (mut-str-len scratch) 1)))

    ;; GNU `read_string_literal' lets raw-byte escapes (\NNN, \xNN in
    ;; 128..255) and multibyte characters share one literal: the string is
    ;; then multibyte and each raw byte is the BYTE8 character #x3FFF00+B,
    ;; stored as C0|((B>>6)&1), 80|(B&3F).  A builder still in unibyte form
    ;; (tag 15) is widened in place when the first multibyte character comes.
    (defun nelisp_reader_scratch_count_high (data i len k)
      (if (>= i len)
          k
        (nelisp_reader_scratch_count_high
         data (+ i 1) len (if (>= (nl_bytes_byte_at data i) 128) (+ k 1) k))))

    (defun nelisp_reader_scratch_widen_byte8 (scratch)
      (let* ((n (mut-str-len scratch))
             (k (nelisp_reader_scratch_count_high (str-bytes-ptr scratch) 0 n 0))
             (pad 0) (i (- n 1)) (j 0) (data 0) (b 0))
        (seq
         (while (< pad k) (seq (mut-str-push-byte scratch 0) (setq pad (+ pad 1))))
         ;; The pushes may have moved the buffer: take its address afterwards.
         (setq data (str-bytes-ptr scratch))
         (setq j (+ n (- k 1)))
         (while (>= i 0)
           (seq
            (setq b (nl_bytes_byte_at data i))
            (if (< b 128)
                (seq (nl_bytes_set_byte data j b) (setq j (- j 1)))
              (seq (nl_bytes_set_byte data j (+ 128 (logand b 63)))
                   (nl_bytes_set_byte data (- j 1) (+ 192 (logand (/ b 64) 1)))
                   (setq j (- j 2))))
            (setq i (- i 1))))
         (nl_mut_str_mark_multibyte scratch)
         1)))

    ;; 1 once SCRATCH is a multibyte (tag 6) builder, widening a unibyte one.
    (defun nelisp_reader_scratch_to_multibyte (scratch)
      (if (= (sexp-tag scratch) 15)
          (nelisp_reader_scratch_widen_byte8 scratch)
        1))

    (defun nelisp_reader_string_plain (str-ptr cursor n scratch)
      (nelisp_reader_string_plain_p str-ptr (vw-known-string-data str-ptr) cursor n scratch))

    (defun nelisp_reader_string_byte8 (dp cursor n first)
      ;; Internal UTF-8 encodes byte8 values as C0/C1 plus a continuation.
      ;; Return the raw byte, or 0 for a non-byte8 sequence.
      (if (and (or (= first 192) (= first 193)) (< (+ cursor 1) n))
          (let* ((next (ptr-byte-at dp (+ cursor 1))))
            (if (= (logand next 192) 128)
                (+ (* (- first 192) 64) next)
              0))
        0))

    (defun nelisp_reader_string_plain_p (str-ptr dp cursor n scratch)
      (let* ((b (ptr-byte-at dp cursor))
             (raw (if (and (or (= b 192) (= b 193))
                           (or (= (sexp-tag str-ptr) 5) (= (sexp-tag str-ptr) 6)))
                      (nelisp_reader_string_byte8 dp cursor n b)
                    0)))
        ;; A plain high source byte belongs to a UTF-8 character; a builder
        ;; made unibyte by a raw-byte escape is widened first.
        (if (/= raw 0)
            (nelisp_reader_string_push_raw_byte (+ cursor 2) scratch raw)
          (if (if (>= b 128) (= (nelisp_reader_scratch_to_multibyte scratch) 0) 0)
              -2
            (nelisp_reader_prog2
             (mut-str-push-byte scratch b)
             (+ cursor 1))))))

    (defun nelisp_reader_string_push_multibyte (next scratch value)
      (if (= (nelisp_reader_scratch_to_multibyte scratch) 0)
          -2
        ;; A three-digit octal escape is at most 511, hence two UTF-8 bytes.
        (nelisp_reader_prog2
         (mut-str-push-byte scratch (+ 192 (/ value 64)))
         (nelisp_reader_prog2
          (mut-str-push-byte scratch
                             (+ 128 (- value (* (/ value 64) 64))))
          next))))

    (defun nelisp_reader_string_push_raw_byte (next scratch value)
      (if (= (sexp-tag scratch) 15)
          (nelisp_reader_prog2
           (mut-str-push-byte scratch value)
           next)
        ;; A high byte already in a tag-6 builder is a UTF-8 character seen
        ;; before this escape: the literal is multibyte and the raw byte is
        ;; its BYTE8 character.
        (if (= (nelisp_reader_scratch_has_high_p scratch) 1)
            (nelisp_reader_prog2
             (mut-str-push-byte scratch (+ 192 (logand (/ value 64) 1)))
             (nelisp_reader_prog2
              (mut-str-push-byte scratch (+ 128 (logand value 63)))
              next))
          (nelisp_reader_prog2
           (nl_mut_str_mark_unibyte scratch)
           (nelisp_reader_prog2
            (mut-str-push-byte scratch value)
            next)))))

    (defun nelisp_reader_string_push_numeric (next scratch value)
      (if (< value 128)
          (nelisp_reader_prog2
           (mut-str-push-byte scratch value)
           next)
        (if (<= value 255)
            (nelisp_reader_string_push_raw_byte next scratch value)
          (nelisp_reader_string_push_multibyte next scratch value))))

    ;; One step per iteration: a plain byte or one escape.  An escape
    ;; allocates, so the source data pointer is re-derived each time.
    (defun nelisp_reader_string_body (str-ptr cursor n scratch)
      (let* ((dp 0) (r -3))
        (seq
         (while (= r -3)
           (if (>= cursor n) (setq r -1)
             (seq
              (setq dp (vw-known-string-data str-ptr))
              (if (= (ptr-byte-at dp cursor) 34)
                  ;; Closing quote.
                  (setq r (+ cursor 1))
                (seq
                 (setq cursor (nelisp_reader_string_body_p
                               str-ptr dp cursor n scratch))
                 (if (< cursor 0) (setq r cursor) 0))))))
         r)))

    ;; Consume what starts at CURSOR; answer the next cursor or an error.
    (defun nelisp_reader_string_body_p (str-ptr dp cursor n scratch)
      (if (= (ptr-byte-at dp cursor) 92)
          (if (>= (+ cursor 1) n)
              -1
            (nelisp_reader_string_escape str-ptr (+ cursor 1) n scratch))
        (nelisp_reader_string_plain_p str-ptr dp cursor n scratch)))

    ;; Modifier-chain state for string escapes: bit 0 Meta, bit 1 Shift,
    ;; bit 2 a modifier that cannot be represented in a string
    ;; (Hyper/Alt/Super), bit 4 Control.  Character literals keep those
    ;; high modifiers as event bits; strings must either fold them into one
    ;; byte or reject the spelling.
    (defun nelisp_reader_string_ctrl_fold (chr)
      (cond
       ((= chr 63) 127)
       ((and (>= chr 64) (<= chr 95)) (logand chr 31))
       ((and (>= chr 97) (<= chr 122)) (logand chr 31))
       ((= chr 32) 0)
       (t -1)))

    (defun nelisp_reader_string_modifier_emit (next scratch state chr)
      (if (= (logand state 4) 4)
          -1
        (let* ((shifted
                (if (and (= (logand state 2) 2)
                         (>= chr 97) (<= chr 122))
                    (- chr 32)
                  chr))
               (controlled
                (if (= (logand state 16) 16)
                    (nelisp_reader_string_ctrl_fold shifted)
                  shifted)))
          (if (< controlled 0)
              -1
            (if (= (logand state 1) 1)
                (if (> controlled 127)
                    -1
                  (nelisp_reader_string_push_raw_byte
                   next scratch (+ controlled 128)))
              (nelisp_reader_string_push_numeric
               next scratch controlled))))))

    (defun nelisp_reader_string_modifier_char (selector escaped)
      ;; Named escapes apply only after a backslash.  The `a' target in
      ;; `\S-a' is the raw letter a, not the `\a' bell escape.
      (if (= escaped 0)
          selector
        (cond
         ((= selector 97) 7)
         ((= selector 98) 8)
         ((= selector 100) 127)
         ((= selector 101) 27)
         ((= selector 102) 12)
         ((= selector 110) 10)
         ((= selector 114) 13)
         ((= selector 115) 32)
         ((= selector 116) 9)
         ((= selector 118) 11)
         (t selector))))

    (defun nelisp_reader_string_modifier
        (str-ptr cursor n scratch state escaped)
      (if (>= cursor n)
          -1
        (let* ((selector (vw-known-string-byte-at str-ptr cursor)))
          (cond
           ;; Meta/Shift/Hyper/Alt/Super prefixes require `-'.  Bare `\s'
           ;; remains the ordinary space escape.
           ((and (= escaped 1)
                 (or (= selector 77) (= selector 83) (= selector 72)
                     (= selector 65)
                     (and (= selector 115) (< (+ cursor 1) n)
                          (= (vw-known-string-byte-at str-ptr (+ cursor 1)) 45))))
            (if (or (>= (+ cursor 1) n)
                    (= (= (vw-known-string-byte-at str-ptr (+ cursor 1)) 45) 0))
                -1
              (let* ((next (+ cursor 2))
                     (next-state
                      (logior state
                              (cond
                               ((= selector 77) 1)
                               ((= selector 83) 2)
                               (t 4)))))
                (if (and (< next n)
                         (= (vw-known-string-byte-at str-ptr next) 92))
                    (nelisp_reader_string_modifier
                     str-ptr (+ next 1) n scratch next-state 1)
                  (nelisp_reader_string_modifier
                   str-ptr next n scratch next-state 0)))))
           ;; Control prefix and caret synonym.
           ((and (= escaped 1) (= selector 67))
            (if (or (>= (+ cursor 1) n)
                    (= (= (vw-known-string-byte-at str-ptr (+ cursor 1)) 45) 0))
                -1
              (let* ((next (+ cursor 2)))
                (if (and (< next n)
                         (= (vw-known-string-byte-at str-ptr next) 92))
                    (nelisp_reader_string_modifier
                     str-ptr (+ next 1) n scratch (logior state 16) 1)
                  (nelisp_reader_string_modifier
                   str-ptr next n scratch (logior state 16) 0)))))
           ((and (= escaped 1) (= selector 94))
            (let* ((next (+ cursor 1)))
              (if (and (< next n)
                       (= (vw-known-string-byte-at str-ptr next) 92))
                  (nelisp_reader_string_modifier
                   str-ptr (+ next 1) n scratch (logior state 16) 1)
                (nelisp_reader_string_modifier
                 str-ptr next n scratch (logior state 16) 0))))
           (t
            (nelisp_reader_string_modifier_emit
             (+ cursor 1) scratch state
             (nelisp_reader_string_modifier_char selector escaped)))))))

    (defun nelisp_reader_string_escape (str-ptr cursor n scratch)
      (let ((selector (vw-known-string-byte-at str-ptr cursor)))
        (cond
         ((or (= selector 32) (= selector 10))
          (+ cursor 1))
         ;; GNU treats a top-level string \s as space, even before `-'.
         ((= selector 115)
          (nelisp_reader_string_push_code (+ cursor 1) scratch 32 0))
         (t (let ((packed (nelisp_reader_escape_scan
                          str-ptr cursor n 1 0 0 1)))
              (if (< packed 0) -1
                (nelisp_reader_string_push_code
                 (/ packed 4294967296) scratch
                 (logand packed 2147483647)
                 (if (= (logand packed 2147483648) 0) 0 1))))))))

    ;; ===========================================================
    ;; Lone-`.' detector by scanning source bytes (no
    ;; `mut-str-byte-at' grammar op exists).
    ;; ===========================================================

    ;; Whether a "." atom that stops at END is the dotted-pair dot: GNU asks
    ;; for a delimiter after it.  Asked only of a one-byte "." atom.
    (defun nelisp_reader_dot_ends_p (str-ptr end)
      (let* ((n (str-len str-ptr))
             (next (if (< end n) (vw-known-string-byte-at str-ptr end) -1)))
        (if (or (< next 0) (<= next 32)
                (= next 34) (= next 39) (= next 59)
                (= next 40) (= next 91) (= next 35)
                (= next 63) (= next 96) (= next 44)
                (and (= next 194) (< (+ end 1) n)
                     (= (vw-known-string-byte-at str-ptr (+ end 1)) 160)))
            1
          0)))

    (defun nelisp_reader_atom_is_lone_dot (str-ptr start end)
      (if (= (- end start) 1)
          (if (= (vw-known-string-byte-at str-ptr start) 46)
              (nelisp_reader_dot_ends_p str-ptr end)
            0)
        0))

    ;; ===========================================================
    ;; Per-token leaf dispatchers.  Each writes the cursor-out
    ;; via `sexp-int-make' (= side effect on the caller-owned
    ;; cursor slot) and returns the kind code.
    ;; ===========================================================

    (defun nelisp_reader_emit_eof (cursor-out-slot cursor)
      (nelisp_reader_prog2 (sexp-int-make cursor-out-slot cursor) 0))

    (defun nelisp_reader_emit_single (cursor-out-slot cursor kind)
      (nelisp_reader_prog2
       (sexp-int-make cursor-out-slot (+ cursor 1)) kind))

    (defun nelisp_reader_emit_double (cursor-out-slot cursor kind)
      (nelisp_reader_prog2
       (sexp-int-make cursor-out-slot (+ cursor 2)) kind))

    (defun nelisp_reader_emit_triple (cursor-out-slot cursor kind)
      (nelisp_reader_prog2
       (sexp-int-make cursor-out-slot (+ cursor 3)) kind))

    (defun nelisp_reader_emit_quadruple (cursor-out-slot cursor kind)
      (nelisp_reader_prog2
       (sexp-int-make cursor-out-slot (+ cursor 4)) kind))

    (defun nelisp_reader_emit_error (cursor-out-slot cursor)
      (nelisp_reader_prog2 (sexp-int-make cursor-out-slot cursor) -1))

    ;; ===========================================================
    ;; Atom lex driver: scan, optionally finalize payload.  END
    ;; is the post-atom cursor (= return value of `scan_atom').
    ;; ===========================================================

    (defun nelisp_reader_lex_atom_finalize
        (str-ptr start end payload-slot cursor-out-slot scratch)
      ;; Doc 238 A1r4: the first byte is read once (a `str-byte-at' on a string
      ;; view re-resolves its data pointer) and shared by the dot test and the
      ;; numeric-starter test; the empty atom (START >= END) reads nothing.
      (let* ((b0 (if (< start end) (vw-known-string-byte-at str-ptr start) 0)))
        (if (= (if (= (- end start) 1)
                   (if (= b0 46) (nelisp_reader_dot_ends_p str-ptr end) 0)
                 0)
               1)
            (nelisp_reader_prog2
             (sexp-int-make cursor-out-slot end)
             10)
          (if (>= start end)
              (nelisp_reader_prog2
               (sexp-int-make cursor-out-slot end)
               -1)
            (nelisp_reader_finalize_classified
             scratch payload-slot cursor-out-slot end
             (if (= (nelisp_reader_classify_first_p b0) 1)
                 (nelisp_reader_classify_step str-ptr start end 0)
               23))))))

    ;; `#:' starts an uninterned symbol.  Unlike an ordinary atom, the
    ;; payload is never classified as a number or a special symbol.
    (defun nelisp_reader_lex_uninterned_symbol
        (str-ptr cursor n payload-slot cursor-out-slot scratch)
      (let* ((end (nelisp_reader_scan_atom str-ptr (+ cursor 2) n scratch)))
        (nelisp_reader_finalize_classified
         scratch payload-slot cursor-out-slot end 29)))

    (defun nelisp_reader_finalize_classified
        (scratch payload-slot cursor-out-slot end kind)
      ;; Write cursor-out, finalize scratch -> payload-slot, return kind.
      (nelisp_reader_prog2
       (sexp-int-make cursor-out-slot end)
       (nelisp_reader_prog2
        (mut-str-finalize scratch payload-slot)
        kind)))

    ;; End of the atom starting at CURSOR when it holds no backslash, else -1.
    (defun nelisp_reader_atom_span_end (dp cursor n)
      (let* ((i cursor) (r -2))
        (seq
         (while (= r -2)
           (if (>= i n) (setq r i)
             (let* ((b (ptr-byte-at dp i)))
               (if (= b 92) (setq r -1)
                 (if (or (= (nelisp_reader_is_atom_term b) 1)
                         (if (>= b 128) (= (nelisp_reader_nbsp_p dp i n) 1) 0))
                     (setq r i)
                   (setq i (+ i 1)))))))
         r)))

    ;; `nelisp_reader_lex_atom_finalize' with the payload copied straight from
    ;; the source bytes [START, END) instead of through the scratch MutStr.
    (defun nelisp_reader_lex_atom_finalize_span
        (str-ptr start end payload-slot cursor-out-slot dp)
      (let* ((b0 (if (< start end) (vw-known-string-byte-at str-ptr start) 0)))
        (if (= (nelisp_reader_atom_is_lone_dot str-ptr start end) 1)
            (nelisp_reader_prog2
             (sexp-int-make cursor-out-slot end)
             10)
          (if (>= start end)
              (nelisp_reader_prog2
               (sexp-int-make cursor-out-slot end)
               -1)
            (nelisp_reader_prog2
             (sexp-int-make cursor-out-slot end)
             (nelisp_reader_prog2
              (extern-call nl_alloc_str (+ dp start) (- end start) payload-slot)
              (if (= (nelisp_reader_classify_first_p b0) 1)
                  (nelisp_reader_classify_step str-ptr start end 0)
                23)))))))

    ;; A leading-dot float gets a "0" prefix below.  A NaN literal keeps its
    ;; integer part as the payload, and lread.c string_to_number leaves -2
    ;; (low 51 bits 2251799813685246) there when that part is empty, so
    ;; ".5e+NaN" gets those digits as its prefix instead.  DOT is the
    ;; offset of the `.'.
    (defun nelisp_reader_dot_nan_p (dp dot n)
      (let* ((e (nelisp_reader_atom_span_end dp dot n)))
        (if (< e (+ dot 7)) 0
          (let* ((x (- e 5)) (i (+ dot 1)) (b (ptr-byte-at dp (- e 5))) (ok 1))
            (seq
             (while (if (= ok 1) (< i x) 0)
               (seq (if (= (nelisp_reader_is_digit (ptr-byte-at dp i)) 1) 0 (setq ok 0))
                    (setq i (+ i 1))))
             (if (= ok 0) 0
               (if (if (= b 101) 1 (= b 69))
                   (if (= (ptr-byte-at dp (+ x 1)) 43)
                       (if (= (ptr-byte-at dp (+ x 2)) 78)
                           (if (= (ptr-byte-at dp (+ x 3)) 97)
                               (= (ptr-byte-at dp (+ x 4)) 78)
                             0)
                         0)
                     0)
                 0)))))))

    ;; The integer part supplied for a leading-dot float at DOT.
    (defun nelisp_reader_push_dot_prefix (dp dot n scratch)
      (if (= (nelisp_reader_dot_nan_p dp dot n) 1)
          (seq
           (mut-str-push-byte scratch 50) (mut-str-push-byte scratch 50)
           (mut-str-push-byte scratch 53) (mut-str-push-byte scratch 49)
           (mut-str-push-byte scratch 55) (mut-str-push-byte scratch 57)
           (mut-str-push-byte scratch 57) (mut-str-push-byte scratch 56)
           (mut-str-push-byte scratch 49) (mut-str-push-byte scratch 51)
           (mut-str-push-byte scratch 54) (mut-str-push-byte scratch 56)
           (mut-str-push-byte scratch 53) (mut-str-push-byte scratch 50)
           (mut-str-push-byte scratch 52) (mut-str-push-byte scratch 54))
        (mut-str-push-byte scratch 48)))

    (defun nelisp_reader_lex_atom
        (str-ptr cursor n payload-slot cursor-out-slot scratch)
      ;; Doc 238 A1r4: resolve the data pointer once and read the first byte
      ;; from it; the dot-float helpers can only answer 1 for a leading `.'
      ;; (46), `+' (43) or `-' (45), so they are consulted only then.
      (let* ((dp (vw-known-string-data str-ptr))
             (b0 (if (< cursor n) (ptr-byte-at dp cursor) 0)))
        (if (= (if (= b0 46)
                   (nelisp_reader_leading_dot_float_p str-ptr cursor n)
                 0) 1)
            (nelisp_reader_prog2
             (nelisp_reader_push_dot_prefix dp cursor n scratch)
             (nelisp_reader_lex_atom_finalize
              str-ptr cursor
              (nelisp_reader_scan_atom_p dp cursor n scratch)
              payload-slot cursor-out-slot scratch))
          (if (= (if (if (= b0 43) 1 (= b0 45))
                     (nelisp_reader_signed_leading_dot_float_p str-ptr cursor n)
                   0) 1)
              (nelisp_reader_prog2
               (mut-str-push-byte scratch b0)
               (nelisp_reader_prog2
                (nelisp_reader_push_dot_prefix dp (+ cursor 1) n scratch)
                (nelisp_reader_lex_atom_finalize
                 str-ptr cursor
                 (nelisp_reader_scan_atom_p dp (+ cursor 1) n scratch)
                 payload-slot cursor-out-slot scratch)))
            (let* ((e (nelisp_reader_atom_span_end dp cursor n)))
              (if (>= e 0)
                  (nelisp_reader_lex_atom_finalize_span
                   str-ptr cursor e payload-slot cursor-out-slot dp)
                (nelisp_reader_lex_atom_finalize
                 str-ptr cursor
                 (nelisp_reader_scan_atom_p dp cursor n scratch)
                 payload-slot cursor-out-slot scratch)))))))

    ;; Whether the atom whose `.' is at DOT is wholly a float, as lread.c
    ;; string_to_number decides: digits, an optional exponent (digits, INF
    ;; or NaN), and nothing else.  `.0.a' is a symbol.
    (defun nelisp_reader_dot_float_p (dp dot n)
      (let* ((e (nelisp_reader_atom_span_end dp dot n)) (i (+ dot 1)))
        (seq
         (while (if (< i e) (= (nelisp_reader_is_digit (ptr-byte-at dp i)) 1) 0)
           (setq i (+ i 1)))
         (if (>= i e) 1
           (if (if (= (ptr-byte-at dp i) 101) 1 (= (ptr-byte-at dp i) 69))
               (seq
                (setq i (+ i 1))
                (if (< i e)
                    (if (if (= (ptr-byte-at dp i) 43) 1
                          (= (ptr-byte-at dp i) 45))
                        (setq i (+ i 1))
                      0)
                  0)
                (nelisp_reader_exponent_p dp i e))
             0)))))

    (defun nelisp_reader_exponent_p (dp start e)
      (let* ((i start))
        (seq
         (while (if (< i e) (= (nelisp_reader_is_digit (ptr-byte-at dp i)) 1) 0)
           (setq i (+ i 1)))
         (if (> i start) (= i e)
           (if (= (- e i) 3)
               (if (= (ptr-byte-at dp i) 73)
                   (if (= (ptr-byte-at dp (+ i 1)) 78)
                       (= (ptr-byte-at dp (+ i 2)) 70)
                     0)
                 (if (= (ptr-byte-at dp i) 78)
                     (if (= (ptr-byte-at dp (+ i 1)) 97)
                         (= (ptr-byte-at dp (+ i 2)) 78)
                       0)
                   0))
             0)))))

    (defun nelisp_reader_leading_dot_float_p (str-ptr cursor n)
      (if (>= (+ cursor 1) n)
          0
        (if (= (vw-known-string-byte-at str-ptr cursor) 46)
            (if (= (nelisp_reader_is_digit (vw-known-string-byte-at str-ptr (+ cursor 1))) 1)
                (nelisp_reader_dot_float_p (vw-known-string-data str-ptr) cursor n)
              0)
          0)))

    (defun nelisp_reader_signed_leading_dot_float_p (str-ptr cursor n)
      (if (>= (+ cursor 2) n)
          0
        (if (if (= (vw-known-string-byte-at str-ptr cursor) 43) 1
              (= (vw-known-string-byte-at str-ptr cursor) 45))
            (nelisp_reader_leading_dot_float_p str-ptr (+ cursor 1) n)
          0)))

    ;; ===========================================================
    ;; String lex driver.
    ;; ===========================================================

    (defun nelisp_reader_lex_string_finalize
        (end-or-err payload-slot cursor-out-slot scratch)
      (if (= end-or-err -2)
          ;; A raw-byte escape and a multibyte character were mixed.
          (nelisp_reader_prog2
           (sexp-int-make cursor-out-slot 0)
           -2)
        (if (< end-or-err 0)
          ;; Error: write a stable cursor (= 0) and return -1.
          (nelisp_reader_prog2
           (sexp-int-make cursor-out-slot 0)
           -1)
          (nelisp_reader_prog2
           (sexp-int-make cursor-out-slot end-or-err)
           (nelisp_reader_prog2
            ;; ASCII literals are unibyte in GNU Emacs.  Preserve that kind
            ;; explicitly so a later aset can store any byte without making
            ;; the same buffer look like malformed UTF-8 through an alias.
            (if (= (nelisp_reader_scratch_has_high_p scratch) 0)
                (nl_mut_str_mark_unibyte scratch)
              0)
            (nelisp_reader_prog2
             (mut-str-finalize scratch payload-slot)
             22))))))

    ;; Span fast path: a literal with no backslash is its own bytes.  Answers
    ;; 2*Q + H, Q the index of the closing quote and H 1 when a byte >= 128
    ;; was seen. A backslash or an internal byte8 needs the general scanner,
    ;; which chooses unibyte when the decoded literal has only raw bytes.
    (defun nelisp_reader_string_span (dp cursor n multibyte)
      (let* ((i cursor) (high 0) (r -2))
        (seq
         (while (= r -2)
           (if (>= i n) (setq r -1)
             (let* ((b (ptr-byte-at dp i)))
               (cond
                ((= b 34) (setq r (+ (* i 2) high)))
                ((= b 92) (setq r -1))
                ((>= b 128)
                 (if (and (= multibyte 1) (or (= b 192) (= b 193))
                          (/= (nelisp_reader_string_byte8 dp i n b) 0))
                     (setq r -1)
                   (seq (setq high 1) (setq i (+ i 1)))))
                (t (setq i (+ i 1)))))))
         r)))

    ;; Same payload as the scratch path: an all-ASCII literal is unibyte (as
    ;; `nelisp_reader_lex_string_finalize' marks it), otherwise multibyte; both
    ;; are built by the producers `mut-str-finalize' itself ends in.
    (defun nelisp_reader_lex_string_span
        (dp cursor packed payload-slot cursor-out-slot)
      (let* ((q (/ packed 2)) (high (- packed (* q 2))))
        (nelisp_reader_prog2
         (sexp-int-make cursor-out-slot (+ q 1))
         (nelisp_reader_prog2
          (if (= high 0)
              (extern-call nl_alloc_unibyte_str (+ dp cursor) (- q cursor) payload-slot)
            (extern-call nl_alloc_str (+ dp cursor) (- q cursor) payload-slot))
          22))))

    (defun nelisp_reader_lex_string
        (str-ptr cursor n payload-slot cursor-out-slot scratch)
      (let* ((dp (vw-known-string-data str-ptr))
             (multibyte (or (= (sexp-tag str-ptr) 5) (= (sexp-tag str-ptr) 6)))
             (packed (nelisp_reader_string_span dp cursor n multibyte)))
        (if (>= packed 0)
            (nelisp_reader_lex_string_span
             dp cursor packed payload-slot cursor-out-slot)
          (nelisp_reader_lex_string_finalize
           (nelisp_reader_string_body str-ptr cursor n scratch)
           payload-slot cursor-out-slot scratch))))

    ;; ===========================================================
    ;; Sharpsign dispatch: `#'' / `#[...' / `##' / `#$' / `#(' / `#N='/`#N#' / `#s(' /
    ;; `#^[' / `#^^[' / `#&' / `#x..' / `#o..' / `#b..' / fail.
    ;; ===========================================================

    (defun nelisp_reader_lex_sharpsign
        (str-ptr cursor n payload-slot cursor-out-slot scratch)
      (if (>= (+ cursor 1) n)
          (nelisp_reader_emit_error cursor-out-slot (+ cursor 1))
        (cond
         ;; `#''  -> function-quote (kind 9), 2-byte token.
         ((= (vw-known-string-byte-at str-ptr (+ cursor 1)) 39)
          (nelisp_reader_emit_double cursor-out-slot cursor 9))
         ;; `#[...' is a callable GNU byte-code function literal.
         ((= (vw-known-string-byte-at str-ptr (+ cursor 1)) 91)
          (nelisp_reader_emit_double cursor-out-slot cursor 15))
         ;; Propertized string.  The parser reads the parenthesized body and
         ;; keeps the first (string) item; this runtime has no text-property
         ;; storage yet, so the remaining range/plist items are discarded.
         ((= (vw-known-string-byte-at str-ptr (+ cursor 1)) 40)
          (nelisp_reader_emit_double cursor-out-slot cursor 13))
         ;; `#&' -> BoolVectorSharp (kind 14).  The parser consumes the
         ;; following decimal length and byte string as ordinary forms.
         ((= (vw-known-string-byte-at str-ptr (+ cursor 1)) 38)
          (nelisp_reader_emit_double cursor-out-slot cursor 14))
         ;; `##' is a complete 2-byte token on its own, exactly like real
         ;; Emacs: `#' immediately followed by a second `#' reads as the
         ;; empty-name symbol (printed back as `##'), consuming only
         ;; those two bytes no matter what follows.  This matters for
         ;; `vendor/llama/llama.el's `##FN' short-lambda shorthand used
         ;; throughout the Magit/Transient/with-editor vendor chain:
         ;; `(##string-prefix-p %2 %1)' must lex as TWO tokens -- `##'
         ;; then `string-prefix-p' -- so `##' resolves through llama's
         ;; `(defalias (quote \#\#) (quote llama))' alias instead of one
         ;; bogus merged symbol literally named "##string-prefix-p" that
         ;; is never `fboundp' (Doc 33 item 241: `void-function:
         ;; (##string-prefix-p)').  The previous behavior here fell
         ;; through to `nelisp_reader_lex_atom' starting at CURSOR (the
         ;; first `#'), which greedily consumes every trailing atom-
         ;; constituent byte and merges `##' with an immediately-
         ;; following identifier.  Emitting a fixed 2-byte Sym token
         ;; instead is behavior-identical for the bare `##' case this
         ;; arm originally targeted (Org's declare-function arglist
         ;; placeholder, always followed by whitespace or `)', where
         ;; `lex_atom' would have stopped after exactly 2 bytes anyway)
         ;; and additionally correct for the `##FN' case.  Pushes the
         ;; two literal `#' bytes into SCRATCH so the parser interns a
         ;; symbol literally named "##" -- matching `\#\#' in real
         ;; Emacs -- which is enough for llama's own `\#\#' alias to
         ;; resolve; true empty-string-symbol identity is not required
         ;; since llama.el aliases both spellings to the same macro.
         ((= (vw-known-string-byte-at str-ptr (+ cursor 1)) 35)
          (nelisp_reader_prog2
           (mut-str-push-byte scratch 35)
           (nelisp_reader_prog2
            (mut-str-push-byte scratch 35)
            (nelisp_reader_finalize_classified
             scratch payload-slot cursor-out-slot (+ cursor 2) 23))))
         ;; Reader variable: the parser resolves this token from its caller's
         ;; dynamic environment.  Keeping a distinct token preserves escaped
         ;; literal input (`\\#\\$') as an ordinary symbol.
         ((= (vw-known-string-byte-at str-ptr (+ cursor 1)) 36)
          (nelisp_reader_emit_double cursor-out-slot cursor 28))
         ;; `#:' -> uninterned symbol.  Scan the name after the prefix and
         ;; preserve its own token kind even for numeric-looking names.
         ((= (vw-known-string-byte-at str-ptr (+ cursor 1)) 58)
          (nelisp_reader_lex_uninterned_symbol
           str-ptr cursor n payload-slot cursor-out-slot scratch))
         ;; Read labels.  The first decimal digit is at CURSOR+1.
         ((= (nelisp_reader_is_digit
              (vw-known-string-byte-at str-ptr (+ cursor 1))) 1)
          (nelisp_reader_lex_label
           str-ptr (+ cursor 1) n payload-slot cursor-out-slot scratch))
         ;; `#s(' -> sharps-paren (kind 11), 3-byte token.
         ((= (vw-known-string-byte-at str-ptr (+ cursor 1)) 115)
          (if (>= (+ cursor 2) n)
              (nelisp_reader_emit_error cursor-out-slot (+ cursor 2))
            (if (= (vw-known-string-byte-at str-ptr (+ cursor 2)) 40)
                (nelisp_reader_emit_triple cursor-out-slot cursor 11)
              (nelisp_reader_emit_error cursor-out-slot (+ cursor 2)))))
         ;; `#^[' / `#^^[' -> char-table/sub-char-table bracket.  The parser
         ;; can distinguish them by the consumed prefix.
         ((= (vw-known-string-byte-at str-ptr (+ cursor 1)) 94)
          (if (>= (+ cursor 2) n)
              (nelisp_reader_emit_error cursor-out-slot (+ cursor 2))
            (if (= (vw-known-string-byte-at str-ptr (+ cursor 2)) 91)
                (nelisp_reader_emit_triple cursor-out-slot cursor 12)
              (if (= (vw-known-string-byte-at str-ptr (+ cursor 2)) 94)
                  (if (>= (+ cursor 3) n)
                      (nelisp_reader_emit_error cursor-out-slot (+ cursor 3))
                    (if (= (vw-known-string-byte-at str-ptr (+ cursor 3)) 91)
                        (nelisp_reader_emit_quadruple
                         cursor-out-slot cursor 12)
                      (nelisp_reader_emit_error
                       cursor-out-slot (+ cursor 3))))
                (nelisp_reader_emit_error cursor-out-slot (+ cursor 2))))))
         ;; `#x..' / `#X..' -> RadixInt (kind 25, base 16).  Pre-push
         ;; the lowercase `x' marker onto SCRATCH so `lex_radix' fits
         ;; the 6-reg ABI.
         ((= (vw-known-string-byte-at str-ptr (+ cursor 1)) 120)
          (nelisp_reader_prog2
           (mut-str-push-byte scratch 120)
           (nelisp_reader_lex_radix str-ptr (+ cursor 2) n
                                    payload-slot cursor-out-slot scratch)))
         ((= (vw-known-string-byte-at str-ptr (+ cursor 1)) 88)
          (nelisp_reader_prog2
           (mut-str-push-byte scratch 120)
           (nelisp_reader_lex_radix str-ptr (+ cursor 2) n
                                    payload-slot cursor-out-slot scratch)))
         ;; `#o..' / `#O..' -> RadixInt (kind 25, base 8).
         ((= (vw-known-string-byte-at str-ptr (+ cursor 1)) 111)
          (nelisp_reader_prog2
           (mut-str-push-byte scratch 111)
           (nelisp_reader_lex_radix str-ptr (+ cursor 2) n
                                    payload-slot cursor-out-slot scratch)))
         ((= (vw-known-string-byte-at str-ptr (+ cursor 1)) 79)
          (nelisp_reader_prog2
           (mut-str-push-byte scratch 111)
           (nelisp_reader_lex_radix str-ptr (+ cursor 2) n
                                    payload-slot cursor-out-slot scratch)))
         ;; `#b..' / `#B..' -> RadixInt (kind 25, base 2).
         ((= (vw-known-string-byte-at str-ptr (+ cursor 1)) 98)
          (nelisp_reader_prog2
           (mut-str-push-byte scratch 98)
           (nelisp_reader_lex_radix str-ptr (+ cursor 2) n
                                    payload-slot cursor-out-slot scratch)))
         ((= (vw-known-string-byte-at str-ptr (+ cursor 1)) 66)
          (nelisp_reader_prog2
           (mut-str-push-byte scratch 98)
           (nelisp_reader_lex_radix str-ptr (+ cursor 2) n
                                    payload-slot cursor-out-slot scratch)))
         (t
          (nelisp_reader_emit_error cursor-out-slot (+ cursor 1))))))

    ;; ===========================================================
    ;; Comma dispatch: `,' or `,@'.
    ;; ===========================================================

    (defun nelisp_reader_lex_comma
        (str-ptr cursor n cursor-out-slot)
      (if (>= (+ cursor 1) n)
          (nelisp_reader_emit_single cursor-out-slot cursor 7)
        (if (= (vw-known-string-byte-at str-ptr (+ cursor 1)) 64)
            (nelisp_reader_emit_double cursor-out-slot cursor 8)
          (nelisp_reader_emit_single cursor-out-slot cursor 7))))

    ;; ===========================================================
    ;; Main dispatch: first byte -> token kind branch.
    ;; ===========================================================

    ;; ===========================================================
    ;; `?'-dispatcher.  The byte after `?' starts a char literal body
    ;; (= kind 24); a bare `?' at EOF is an error, as in GNU.
    ;; ===========================================================

    (defun nelisp_reader_lex_question
        (str-ptr cursor n payload-slot cursor-out-slot scratch)
      (if (>= (+ cursor 1) n)
          ;; Bare `?' at EOF is an incomplete literal: GNU signals
          ;; end-of-file.  The error token declines the form, and the
          ;; interpreted reader reports it.
          (nelisp_reader_lex_char
           str-ptr (+ cursor 1) n payload-slot cursor-out-slot scratch)
        ;; `?' followed by ANY character is that character, whitespace
        ;; included: Emacs reads `? ' as 32 and `?' + newline as 10.  This
        ;; used to send whitespace to the atom lexer instead, so `(setq x
        ;; ? )' -- valid Elisp -- failed to `load' with `void-variable: (?)'
        ;; while stock Emacs 30.1 answers 32.  Found by giving `read' the
        ;; native path (Doc 201 §6.9 item 5) and then comparing the two
        ;; readers against each other: on `?x' the native one was right and
        ;; `nelisp--rd-one' had no `?' arm at all, and on `? ' it was the
        ;; other way round.  `standalone-reader-reader-parity-smoke' is the
        ;; check whose absence let both survive.
        (nelisp_reader_lex_char
         str-ptr (+ cursor 1) n payload-slot cursor-out-slot scratch)))

    (defun nelisp_reader_dispatch
        (str-ptr cursor n payload-slot cursor-out-slot scratch)
      (if (>= cursor n)
          (nelisp_reader_emit_eof cursor-out-slot cursor)
        ;; First byte at CURSOR drives the dispatch.  Re-read at
        ;; each arm via `str-byte-at' rather than passing as a
        ;; 7th arg (= would exceed AOT's 6-reg ABI).
        ;; Doc 238 A1: read the byte once (each `str-byte-at' on a string view
        ;; re-resolves the data pointer), then dispatch on it.
        (let* ((b0 (vw-known-string-byte-at str-ptr cursor)))
        (cond
         ((= b0 40)
          (nelisp_reader_emit_single cursor-out-slot cursor 1))
         ((= b0 41)
          (nelisp_reader_emit_single cursor-out-slot cursor 2))
         ((= b0 91)
          (nelisp_reader_emit_single cursor-out-slot cursor 3))
         ((= b0 93)
          (nelisp_reader_emit_single cursor-out-slot cursor 4))
         ((= b0 39)
          (nelisp_reader_emit_single cursor-out-slot cursor 5))
         ((= b0 96)
          (nelisp_reader_emit_single cursor-out-slot cursor 6))
         ((= b0 44)
          (nelisp_reader_lex_comma str-ptr cursor n cursor-out-slot))
         ((= b0 35)
          (nelisp_reader_lex_sharpsign
           str-ptr cursor n payload-slot cursor-out-slot scratch))
         ((= b0 34)
          (nelisp_reader_lex_string
           str-ptr (+ cursor 1) n payload-slot cursor-out-slot scratch))
         ((= b0 63)
          (nelisp_reader_lex_question
           str-ptr cursor n payload-slot cursor-out-slot scratch))
         (t
          (nelisp_reader_lex_atom
           str-ptr cursor n payload-slot cursor-out-slot scratch))))))

    ;; ===========================================================
    ;; Top-level entry.  Skips leading whitespace + comments,
    ;; then dispatches.
    ;; ===========================================================

    (defun nelisp_reader_lex_one
        (str-ptr cursor payload-slot cursor-out-slot scratch)
      ;; Doc 238 A1r4: length and data pointer resolved once each.
      (let* ((n (str-len str-ptr))
             (dp (vw-known-string-data str-ptr)))
        (nelisp_reader_dispatch
         str-ptr
         (nelisp_reader_skip_ws_p dp cursor n)
         n
         payload-slot cursor-out-slot scratch))))

  "AOT source for Doc 116 §116.A pure-elisp Reader lexer.

Implements the tokenizer state machine in `reader/lexer.rs' as a
collection of tail-recursive defuns sharing the SCRATCH MutStr and
the source `Sexp::Str' pointer.  Returns an i64 token kind code;
the Rust safe wrapper assembles the final `(KIND-SYM . PAYLOAD)'
Sexp::Cons that the §116.B parser will consume.

Kinds: 0 EOF, 1 LParen, 2 RParen, 3 LBracket, 4 RBracket, 5 Quote,
6 Backquote, 7 Comma, 8 CommaAt, 9 FunctionQuote, 10 Dot,
11 SharpsParen, 12 CharTableBracket, 13 PropertizedString, 20 Int,
21 Float, 22 Str, 23 Sym, 24 Char, 25 RadixInt, 26 LabelDef,
27 LabelRef, -1 Error.")

(provide 'nelisp-cc-reader-lexer)

;;; nelisp-cc-reader-lexer.el ends here
