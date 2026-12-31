;;; nelisp-cc-regexp-compile.el --- native regexp compiler  -*- lexical-binding: t; -*-

;; Port of `nlre--parse' and `nlre--nat-compile' (nelisp-stdlib-regexp.el)
;; to the native dialect.  The programs must be byte-identical.  The search
;; leaves call it on a table miss (`nl_rx_compile'); constructs it does not
;; handle answer "unsupported" and are compiled by Lisp.
;;
;; (nl_rxc_compile SRC LEN FLAGS ARENA), FLAGS bit 0 = multibyte pattern,
;; bit 1 = case folding, bit 2 = syntax codes follow the arena.  ARENA holds `nl_rxc_arena_bytes' LEN bytes.
;; The program is left at ARENA+(ptr-read-u64 ARENA 80); the result is its
;; byte length, -CODE for an invalid regexp, or -100 for unsupported.
;; CODE: 1 trailing backslash, 2 unmatched \(, 3 unmatched \),
;; 4 invalid \{\}, 5 unmatched \{, 6 unmatched [, 7 class name,
;; 8 premature end, 9 invalid regexp, 10 back reference, 11 too big.
;;
;; State words (byte offsets): 0 src, 8 len, 16 pos, 24 gcount, 32 nodes,
;; 40 error, 48 flags, 56 pc, 64 nloops, 72 unsupported, 80 output offset,
;; 88 node base, 96 code base, 104 map base, 112 maps used, 120 ng,
;; 128 open-group depth, 136 wide literal (cons flag), 144 needs-syn,
;; 152 needs-cls, 160 closed/wide group base, 168 scratch first map.
;; A node is [tag a b next], an index; index 0 is "none".
;; Tags: 1 lit 2 any 3 bol 4 eol 5 set(map,neg,ascii-only) 6 word(neg)
;; 7 wordb 8 wordedge 9 symedge 10 syntax(class,neg) 12 backref 13 bos
;; 14 eos 15 point 16 group(n,child) 17 seq(first) 18 alt(first seq)
;; 19 star 20 lazystar 21 plus 22 lazyplus 23 opt 24 lazyopt
;; 25 bounded(child,extra) 26 repeat(child,count)

(require 'nelisp-regexp-native-layout)
(require 'nelisp-stdlib-unicode)

;; One word per record of the standard equivalence table: START (18 bits),
;; END (18 bits), STEP minus 1 (1 bit) and DELTA biased by 2^19.  The word
;; stays a fixnum in the host.
(eval-and-compile
  (defun nelisp-cc-regexp-compile--equiv-words ()
    "Pack `nelisp--unicode-equivalence-ranges', which the Lisp compiler reads."
    (let ((table nelisp--unicode-equivalence-ranges) (i 0) (words nil))
      (while (< i (length table))
        (let ((lo (aref table i)) (hi (aref table (+ i 1)))
              (step (aref table (+ i 2))) (delta (aref table (+ i 3))))
          (unless (and (memq step '(1 2)) (< (abs delta) 524288) (< hi 262144))
            (error "equivalence record does not fit: %d" i))
          (push (logior lo (ash hi 18) (ash (1- step) 36)
                        (ash (+ delta 524288) 37))
                words))
        (setq i (+ i 4)))
      (nreverse words)))
  (defun nelisp-cc-regexp-compile--equiv-defuns ()
    "Functions writing the packed records to B, in chunks of 64."
    (let ((words (nelisp-cc-regexp-compile--equiv-words))
          (at 0) (part 0) (defuns nil) (calls nil))
      (while words
        (let ((forms nil) (k 0))
          (while (and words (< k 64))
            (push `(ptr-write-u64 b ,(* at 8) ,(pop words)) forms)
            (setq at (1+ at) k (1+ k)))
          (let ((name (intern (format "nl_rxc_equiv_fill%d" part))))
            (push `(defun ,name (b) (seq ,@(nreverse forms) 0)) defuns)
            (push `(,name b) calls)
            (setq part (1+ part)))))
      (append (nreverse defuns)
              (list `(defun nl_rxc_equiv_fill (b)
                       (seq ,@(nreverse calls) ,at)))))))

(defconst nelisp-cc-regexp-compile--source
  `(seq
    (defun nl_rxc_g (x o) (ptr-read-u64 x o))
    (defun nl_rxc_p (x o v) (ptr-write-u64 x o v))
    (defun nl_rxc_fail (x code)
      (seq (if (= (nl_rxc_g x 40) 0) (nl_rxc_p x 40 code) 0)
           (nl_rxc_p x 16 (nl_rxc_g x 8))
           0))
    (defun nl_rxc_unsup (x) (nl_rxc_p x 72 1))
    ;; Byte at I, or -1 past the end.
    (defun nl_rxc_b (x i)
      (if (< i (nl_rxc_g x 8)) (heap-read-u8 (nl_rxc_g x 0) i) -1))
    ;; Character at I as CHAR*8+WIDTH.  A unibyte byte is its own character;
    ;; lead bytes 192 and 193 are the raw bytes of a multibyte string.  With
    ;; FLAGS bit 4 (a unibyte regexp under a custom table) an upper byte is
    ;; the raw character.
    (defun nl_rxc_dec (x i)
      (let* ((c (nl_rxc_b x i)))
        (if (if (< c 128) 1 (= (logand (nl_rxc_g x 48) 1) 0)) (+ (* c 8) 1)
          (if (/= (logand (nl_rxc_g x 48) 16) 0) (+ (* (+ c 4194048) 8) 1)
          (if (< c 194)
              (+ (* (+ 4194176 (+ (* (logand c 1) 64) (logand (nl_rxc_b x (+ i 1)) 63))) 8) 2)
            (let* ((w (if (< c 224) 2 (if (< c 240) 3 (if (< c 248) 4 5))))
                   (v (logand c (if (= w 2) 31 (if (= w 3) 15 (if (= w 4) 7 3)))))
                   (k 1))
              (seq (while (< k w)
                     (seq (setq v (+ (* v 64) (logand (nl_rxc_b x (+ i k)) 63)))
                          (setq k (+ k 1))))
                   (+ (* v 8) w))))))))
    (defun nl_rxc_node (x tag a b)
      (let* ((k (+ (nl_rxc_g x 32) 1))
             (p (+ x (+ (nl_rxc_g x 88) (* k 32)))))
        (seq (nl_rxc_p x 32 k)
             (ptr-write-u64 p 0 tag) (ptr-write-u64 p 8 a)
             (ptr-write-u64 p 16 b) (ptr-write-u64 p 24 0)
             k)))
    (defun nl_rxc_f (x k o)
      (ptr-read-u64 (+ x (+ (nl_rxc_g x 88) (* k 32))) o))
    (defun nl_rxc_setf (x k o v)
      (ptr-write-u64 (+ x (+ (nl_rxc_g x 88) (* k 32))) o v))
    (defun nl_rxc_at2 (x c d)
      (if (= (nl_rxc_b x (nl_rxc_g x 16)) c)
          (= (nl_rxc_b x (+ (nl_rxc_g x 16) 1)) d)
        0))
    (defun nl_rxc_parse_alt (x)
      (let* ((first (nl_rxc_parse_seq x)) (last first) (more 1) (count 1))
        (seq
         (while (= more 1)
           (if (= (nl_rxc_at2 x 92 124) 1)
               (seq (nl_rxc_p x 16 (+ (nl_rxc_g x 16) 2))
                    (let* ((s (nl_rxc_parse_seq x)))
                      (seq (nl_rxc_setf x last 24 s) (setq last s)
                           (setq count (+ count 1)))))
             (setq more 0)))
         (if (= count 1) first (nl_rxc_node x 18 first 0)))))
    ;; GNU at_begline_loc_p: 1 when a `^' at I is an anchor, not a character:
    ;; first of all, or after \\( , \\(?N: or \\| .
    (defun nl_rxc_begline_p (x i)
      (if (= i 0) 1
        (let* ((j (- i 1)) (c (nl_rxc_b x j)) (n 0))
          (seq
           (if (= c 58)
               (seq (setq j (- j 1))
                    (while (if (> j 0)
                               (if (>= (nl_rxc_b x j) 48) (<= (nl_rxc_b x j) 57) 0)
                             0)
                      (setq j (- j 1)))
                    (if (if (> j 0) (= (nl_rxc_b x j) 63) 0)
                        (seq (setq j (- j 1))
                             (if (= (nl_rxc_b x j) 40) 0 (setq n -1)))
                      (setq n -1)))
             (if (if (= c 40) 1 (= c 124)) 0 (setq n -1)))
           (if (< n 0) 0
             (seq (while (if (> j 0) (= (nl_rxc_b x (- j 1)) 92) 0)
                    (seq (setq j (- j 1)) (setq n (+ n 1))))
                  (logand n 1)))))))
    ;; GNU at_endline_loc_p for a `$' at I.
    (defun nl_rxc_endline_p (x i)
      (let* ((d (nl_rxc_b x (+ i 1))) (e (nl_rxc_b x (+ i 2))))
        (if (< d 0) 1 (if (= d 92) (if (= e 41) 1 (= e 124)) 0))))
    ;; A seq node whose children are chained through their next word.
    (defun nl_rxc_parse_seq (x)
      (let* ((seqn (nl_rxc_node x 17 0 0)) (tail 0) (more 1))
        (seq
         (while (if (= more 1) (< (nl_rxc_g x 16) (nl_rxc_g x 8)) 0)
           (let* ((i (nl_rxc_g x 16)) (c (nl_rxc_b x i))
                  (d (nl_rxc_b x (+ i 1))))
             (if (if (= c 92) (if (= d 124) 1 (= d 41)) 0)
                 (setq more 0)
               (let* ((special (if (= c 46) 1
                                 (if (= c 94) (nl_rxc_begline_p x i)
                                   (if (= c 36) (nl_rxc_endline_p x i)
                                     (if (= c 91) 1 (= c 92))))))
                      (dec (if (= special 0) (nl_rxc_dec x i) 0))
                      (next (+ i (logand dec 7)))
                      (q (nl_rxc_b x next))
                      (plain (if (= special 1) 0
                               (if (= q 42) 0 (if (= q 43) 0 (if (= q 63) 0
                                                               (/= q 92)))))))
                 (if (= plain 1)
                     (let* ((k (nl_rxc_node x 1 (sar dec 3) 0)))
                       (seq (if (= tail 0) (nl_rxc_setf x seqn 8 k)
                              (nl_rxc_setf x tail 24 k))
                            (setq tail k)
                            (nl_rxc_p x 16 next)))
                   (setq tail (nl_rxc_piece x seqn tail))))))))
        seqn))
    (defun nl_rxc_append (x seqn tail k)
      (seq (if (= tail 0) (nl_rxc_setf x seqn 8 k) (nl_rxc_setf x tail 24 k))
           k))
    ;; The node tag for the run of `*', `+' and `?' at the current position,
    ;; which is skipped; 0 without one.  GNU regex-emacs.c collapses the run
    ;; into one operator: any `*' or `?' allows zero, any `*' or `+' many, and
    ;; a `?' after another operator only makes the loop lazy.
    (defun nl_rxc_run_tag (x)
      (let* ((zero 0) (many 0) (lazy 0) (q (nl_rxc_b x (nl_rxc_g x 16))))
        (seq
         (while (if (= q 42) 1 (if (= q 43) 1 (= q 63)))
           (seq (if (if (= q 63) (if (= zero 1) 1 (= many 1)) 0) (setq lazy 1)
                  (seq (if (/= q 43) (setq zero 1) 0)
                       (if (/= q 63) (setq many 1) 0)))
                (nl_rxc_p x 16 (+ (nl_rxc_g x 16) 1))
                (setq q (nl_rxc_b x (nl_rxc_g x 16)))))
         (if (= many 1) (+ (if (= zero 1) 19 21) lazy)
           (if (= zero 1) (+ 23 lazy) 0)))))
    ;; 1 when a repetition operator starts at the current position.
    (defun nl_rxc_repeats_p (x)
      (let* ((q (nl_rxc_b x (nl_rxc_g x 16))))
        (if (if (= q 42) 1 (if (= q 43) 1 (= q 63))) 1 (nl_rxc_at2 x 92 123))))
    ;; One atom with its operators, each applied to all before it; answer the
    ;; new tail of SEQN.
    (defun nl_rxc_piece (x seqn tail)
      (let* ((atom (nl_rxc_atom x)) (j (nl_rxc_g x 16)) (q (nl_rxc_b x j)) (more 1))
        (if (/= (nl_rxc_g x 40) 0) tail
          ;; Nothing to repeat after `^' (tag 3) or \\=` (tag 13).
          (if (if (if (= atom 0) 0
                    (if (= (nl_rxc_f x atom 0) 3) (= (nl_rxc_b x (- j 1)) 94)
                      (= (nl_rxc_f x atom 0) 13)))
                  (if (if (= q 42) 1 (if (= q 43) 1 (= q 63))) 1
                    (nl_rxc_at2 x 92 123))
                0)
              (nl_rxc_append x seqn tail atom)
            (seq
             (while (= more 1)
               (let* ((tag (nl_rxc_run_tag x)))
                 (if (/= tag 0) (setq atom (nl_rxc_node x tag atom 0))
                   (if (= (nl_rxc_at2 x 92 123) 0)
                       (seq (setq tail (nl_rxc_append x seqn tail atom)) (setq more 0))
                     (let* ((sub (nl_rxc_node x 17 0 0))
                            (last (seq (nl_rxc_p x 16 (+ (nl_rxc_g x 16) 2))
                                       (nl_rxc_brace x sub 0 atom))))
                       (if (/= (nl_rxc_g x 40) 0) (setq more 0)
                         (if (= (nl_rxc_repeats_p x) 1) (setq atom sub)
                           (seq (if (= last 0) 0
                                  (seq (nl_rxc_append x seqn tail (nl_rxc_f x sub 8))
                                       (setq tail last)))
                                (setq more 0)))))))))
             tail)))))
    ;; Digits at the current position, or DFLT without any.
    (defun nl_rxc_count (x dflt)
      (let* ((v -1) (c (nl_rxc_b x (nl_rxc_g x 16))))
        (seq
         (while (if (>= c 48) (<= c 57) 0)
           (seq (setq v (+ (* (if (< v 0) 0 v) 10) (- c 48)))
                (nl_rxc_p x 16 (+ (nl_rxc_g x 16) 1))
                (if (> v 65535) (seq (nl_rxc_fail x 4) (setq c 0))
                  (setq c (nl_rxc_b x (nl_rxc_g x 16))))))
         (if (= (nl_rxc_g x 16) (nl_rxc_g x 8)) (nl_rxc_fail x 5) 0)
         (if (< v 0) dflt v))))
    ;; Interval after \{.  -1 as the upper bound means none.
    (defun nl_rxc_brace (x seqn tail atom)
      (let* ((minv (nl_rxc_count x 0))
             (maxv (if (= (nl_rxc_b x (nl_rxc_g x 16)) 44)
                       (seq (nl_rxc_p x 16 (+ (nl_rxc_g x 16) 1))
                            (nl_rxc_count x -1))
                     minv))
             (close (nl_rxc_g x 16)))
        (if (/= (nl_rxc_g x 40) 0) tail
          (if (if (if (< maxv 0) 0 (> minv maxv)) 1
                (/= (nl_rxc_b x close) 92))
              (seq (nl_rxc_fail x 4) tail)
            (if (= (+ close 1) (nl_rxc_g x 8)) (seq (nl_rxc_fail x 1) tail)
              (if (/= (nl_rxc_b x (+ close 1)) 125) (seq (nl_rxc_fail x 4) tail)
                (seq
                 (nl_rxc_p x 16 (+ close 2))
                 (if (= atom 0) (setq minv (setq maxv 0)) 0)
                 (if (> minv 16)
                     (setq tail (nl_rxc_append x seqn tail
                                               (nl_rxc_node x 26 atom minv)))
                   (let* ((k 0))
                     (while (< k minv)
                       (seq (setq tail (nl_rxc_append
                                        x seqn tail (nl_rxc_copy x atom)))
                            (setq k (+ k 1))))))
                 (if (if (< maxv 0) (/= atom 0) 0)
                     (setq tail (nl_rxc_append x seqn tail
                                               (nl_rxc_node x 19 atom 0)))
                   (if (> maxv minv)
                       (setq tail (nl_rxc_append
                                   x seqn tail
                                   (nl_rxc_node x 25 atom (- maxv minv))))
                     0))
                 tail)))))))
    (defun nl_rxc_copy (x k)
      (nl_rxc_node x (nl_rxc_f x k 0) (nl_rxc_f x k 8) (nl_rxc_f x k 16)))
    ;; GNU regex-emacs.c: `^' is an anchor only at the start of the pattern or
    ;; after \\( \\| \\(?N:, and `$' only at the end or before \\) \\|.
    ;; Anywhere else each is an ordinary character.
    (defun nl_rxc_odd_backslashes (x p)
      (let* ((q p))
        (seq (while (if (> q 0) (= (nl_rxc_b x (- q 1)) 92) 0) (setq q (- q 1)))
             (logand (- p q) 1))))
    (defun nl_rxc_bol_p (x i)
      (if (= i 0) 1
        (if (< i 2) 0
          (let* ((p (- i 1)) (c (nl_rxc_b x p)))
            (if (if (= c 40) 1 (= c 124)) (nl_rxc_odd_backslashes x p)
              (if (= c 58)
                  (let* ((q p))
                    (seq
                     (while (if (> q 0)
                                (if (>= (nl_rxc_b x (- q 1)) 48)
                                    (<= (nl_rxc_b x (- q 1)) 57) 0)
                              0)
                       (setq q (- q 1)))
                     (if (if (> q 1)
                             (if (= (nl_rxc_b x (- q 1)) 63)
                                 (= (nl_rxc_b x (- q 2)) 40) 0)
                           0)
                         (nl_rxc_odd_backslashes x (- q 2))
                       0)))
                0))))))
    (defun nl_rxc_eol_p (x i)
      (if (= (+ i 1) (nl_rxc_g x 8)) 1
        (if (= (nl_rxc_b x (+ i 1)) 92)
            (if (= (nl_rxc_b x (+ i 2)) 41) 1 (= (nl_rxc_b x (+ i 2)) 124))
          0)))
    (defun nl_rxc_atom (x)
      (let* ((i (nl_rxc_g x 16)) (c (nl_rxc_b x i)) (d (nl_rxc_b x (+ i 1))))
        (seq
         (nl_rxc_p x 16 (+ i 1))
         (if (= c 46) (nl_rxc_node x 2 0 0)
           (if (= c 94) (if (= (nl_rxc_bol_p x i) 1) (nl_rxc_node x 3 0 0)
                          (nl_rxc_node x 1 94 0))
             (if (= c 36) (if (= (nl_rxc_eol_p x i) 1) (nl_rxc_node x 4 0 0)
                            (nl_rxc_node x 1 36 0))
               (if (= c 91) (nl_rxc_set x)
                 (if (= c 92)
                     (if (< d 0) (nl_rxc_fail x 1)
                       (seq (nl_rxc_p x 16 (+ i 2)) (nl_rxc_escape x i d)))
                   (let* ((dec (nl_rxc_dec x i)))
                     (seq (nl_rxc_p x 16 (+ i (logand dec 7)))
                          (nl_rxc_node x 1 (sar dec 3) 0)))))))))))
    (defun nl_rxc_escape (x i d)
      (if (= d 40) (nl_rxc_group x)
        (if (= d 123)
            ;; An interval with nothing to repeat is validated, then the
            ;; brace is a literal.
            (seq (nl_rxc_brace x 0 0 0)
                 (if (= (nl_rxc_g x 40) 0) (nl_rxc_p x 16 (+ i 2)) 0)
                 (nl_rxc_node x 1 123 0))
          (if (= d 119) (nl_rxc_node x 6 0 0)
            (if (= d 87) (nl_rxc_node x 6 1 0)
              (if (= d 98) (nl_rxc_node x 7 0 0)
                (if (= d 66) (nl_rxc_node x 7 1 0)
                  (if (= d 60) (nl_rxc_node x 8 0 0)
                    (if (= d 62) (nl_rxc_node x 8 1 0)
                      (nl_rxc_escape2 x i d))))))))))
    (defun nl_rxc_escape2 (x i d)
      (let* ((e (nl_rxc_b x (+ i 2))))
        (if (if (= d 95) (if (= e 60) 1 (= e 62)) 0)
            (seq (nl_rxc_p x 16 (+ i 3))
                 (nl_rxc_node x 9 (if (= e 62) 1 0) 0))
          (if (if (= d 115) 1 (= d 83))
              (if (< e 0) (seq (nl_rxc_fail x 8) (nl_rxc_node x 10 0 0))
                (let* ((dec (nl_rxc_dec x (+ i 2))))
                  (seq (nl_rxc_p x 16 (+ i (+ 2 (logand dec 7))))
                       (nl_rxc_node x 10 (sar dec 3) (if (= d 83) 1 0)))))
            (if (if (= d 99) 1 (= d 67))
                (if (if (< e 32) 1 (> e 126)) (nl_rxc_fail x 9)
                  (seq (nl_rxc_p x 16 (+ i 3))
                       (nl_rxc_node x 27 e (if (= d 67) 1 0))))
              (if (if (>= d 49) (<= d 57) 0)
                  (if (> (- d 48) (nl_rxc_g x 24)) (nl_rxc_fail x 10)
                    (nl_rxc_node x 12 (- d 48) 0))
                (if (= d 96) (nl_rxc_node x 13 0 0)
                  (if (= d 39) (nl_rxc_node x 14 0 0)
                    (if (= d 61) (nl_rxc_node x 15 0 0)
                      (let* ((dec (nl_rxc_dec x (+ i 1))))
                        (seq (nl_rxc_p x 16 (+ i (+ 1 (logand dec 7))))
                             (nl_rxc_node x 1 (sar dec 3) 0))))))))))))
    (defun nl_rxc_group (x)
      (let* ((shy 0) (explicit 0))
        (seq
         (if (= (nl_rxc_b x (nl_rxc_g x 16)) 63)
             (let* ((m (+ (nl_rxc_g x 16) 1)) (num -1) (c (nl_rxc_b x m)))
               (seq
                (if (= c 48) (nl_rxc_fail x 9) 0)
                (while (if (>= c 48) (<= c 57) 0)
                  (seq (setq num (+ (* (if (< num 0) 0 num) 10) (- c 48)))
                       (if (> num 2147483647) (seq (nl_rxc_fail x 11) (setq c 0))
                         (seq (setq m (+ m 1)) (setq c (nl_rxc_b x m))))))
                (if (if (= c 58) (= (nl_rxc_g x 40) 0) 0)
                    (seq (if (< num 0) (setq shy 1) (setq explicit num))
                         (nl_rxc_p x 16 (+ m 1)))
                  0)))
           0)
         (let* ((gn (if (= shy 1) 0
                      (if (> explicit 0) explicit
                        (seq (nl_rxc_p x 24 (+ (nl_rxc_g x 24) 1))
                             (nl_rxc_g x 24))))))
           (seq
            (if (> explicit (nl_rxc_g x 24)) (nl_rxc_p x 24 explicit) 0)
            (let* ((inner (nl_rxc_parse_alt x)))
              (if (/= (nl_rxc_g x 40) 0) 0
                (if (= (nl_rxc_at2 x 92 41) 0) (nl_rxc_fail x 2)
                  (seq (nl_rxc_p x 16 (+ (nl_rxc_g x 16) 2))
                       (if (if (= gn 0) 1 (> gn 255)) inner
                         (nl_rxc_node x 16 gn inner)))))))))))
    ;; Character class names: answer the mask (the POSIX mask bits of the
    ;; matcher, higher bits for the classes it needs none for), -1 if unknown.
    ;; W packs up to 8 bytes of the name.
    (defun nl_rxc_class (w len)
      (if (if (= len 5) (= w 499984591204) 0) 4096
      (if (if (= len 6) (= w 127996055348344) 0) 8192
      (if (if (= len 5) (= w 452739691361) 0) 16384
      (if (if (= len 5) (= w 465776701027) 0) 32768
      (if (if (= len 8) (= w 7595711593744068462) 0) 65664
      (if (if (= len 9) (= w 8392847585645983085) 0) 128
      (if (if (= len 7) (= w 28557037338717813) 0) 131072
      (if (if (= len 5) (= w 418364025953) 0) 1
      (if (if (= len 5) (= w 470121606241) 0) 2
      (if (if (= len 4) (= w 1685221239) 0) 4
      (if (if (= len 5) (= w 491328139381) 0) 8
      (if (if (= len 5) (= w 491328597868) 0) 16
      (if (if (= len 5) (= w 435459027059) 0) 32
      (if (if (= len 5) (= w 461413379170) 0) 2048
      (if (if (= len 5) (= w 499884389744) 0) 64
      (if (if (= len 5) (= w 448562033255) 0) 512
      (if (if (= len 5) (= w 500068610672) 0) 1024
      -1))))))))))))))))))
    (defun nl_rxc_range (map lo hi)
      (seq (while (if (<= lo hi) (< lo 128) 0)
             (seq (ptr-write-u8 map lo 1) (setq lo (+ lo 1))))
           0))
    (defun nl_rxc_range_bytes (x) (+ (* (nl_rxc_g x 8) 32) 2234624))
    (defun nl_rxc_addr (x lo hi)
      (let* ((n (nl_rxc_g x 208)) (p (+ x (+ (nl_rxc_g x 200) (* n 16)))))
        ;; The range list is bounded; past it the pattern is too big.
        (if (>= (* n 16) (nl_rxc_range_bytes x)) (nl_rxc_fail x 11)
          (seq (ptr-write-u64 p 0 lo) (ptr-write-u64 p 8 hi)
               (nl_rxc_p x 208 (+ n 1))))))
    ;; Record the member range LO..HI of the set with membership map MAP.
    ;; Upper bytes of a unibyte pattern keep their raw-byte identity
    ;; (`nlre--set-kind-ranges').
    ;; GNU splits a range from ASCII to a raw byte: the ASCII part, then the
    ;; raw bytes.  One from another character to a raw byte is empty.
    (defun nl_rxc_member_range (x map lo hi)
      (if (if (>= hi 4194176) (if (>= lo 128) (< lo 4194176) 0) 0) 0
        (seq
         (nl_rxc_range map lo hi)
         (if (< hi 128) (nl_rxc_addr x lo hi)
           (seq
            (ptr-write-u64 map 144 (+ (ptr-read-u64 map 144) 1))
            (if (/= (logand (nl_rxc_g x 48) 1) 0)
                (seq
                 (if (if (< lo 128) (>= hi 4194176) 0)
                     (seq (nl_rxc_addr x lo 127) (setq lo 4194176))
                   0)
                 (nl_rxc_addr x lo hi))
              (seq (if (< lo 128) (seq (nl_rxc_addr x lo 127) (setq lo 128)) 0)
                   (nl_rxc_addr x (+ lo 4194048) (+ hi 4194048))))))
         (ptr-write-u64 map 136 (- (nl_rxc_g x 208) (ptr-read-u64 map 128))))))
    ;; A set after [.  The node holds the ASCII membership map of the ranges
    ;; and, in the B word, neg + 2*class bits + 64*ranges.  The map block also
    ;; holds the first range (128), the range count (136) and the number of
    ;; members reaching past ASCII (144).
    (defun nl_rxc_set (x)
      (let* ((map (+ x (+ (nl_rxc_g x 104) (* (nl_rxc_g x 112) 256))))
             (i (nl_rxc_g x 16)) (neg 0) (classes 0) (more 1) (k 0))
        (seq
         (nl_rxc_p x 112 (+ (nl_rxc_g x 112) 1))
         (while (< k 32) (seq (ptr-write-u64 map (* k 8) 0) (setq k (+ k 1))))
         (ptr-write-u64 map 128 (nl_rxc_g x 208))
         (if (= (nl_rxc_b x i) 94) (seq (setq neg 1) (setq i (+ i 1))) 0)
         (if (= (nl_rxc_b x i) 93)
             ;; "[]-" at the end: the range has no end character.
             (if (if (= (nl_rxc_b x (+ i 1)) 45) (= (+ i 2) (nl_rxc_g x 8)) 0)
                 (seq (nl_rxc_fail x 8) (setq more 0))
               (if (if (= (nl_rxc_b x (+ i 1)) 45)
                       (if (>= (nl_rxc_b x (+ i 2)) 0) (/= (nl_rxc_b x (+ i 2)) 93) 0)
                     0)
                   (let* ((de (nl_rxc_dec x (+ i 2))))
                     (seq (nl_rxc_member_range x map 93 (sar de 3))
                          (setq i (+ i (+ 2 (logand de 7))))))
                 (seq (nl_rxc_member_range x map 93 93)
                      (setq i (+ i 1)))))
           0)
         (while (if (= more 1) (< i (nl_rxc_g x 8)) 0)
           (let* ((c (nl_rxc_b x i)) (d (nl_rxc_b x (+ i 1))) (end -1))
             (seq
              (if (if (= c 91) (= d 58) 0)
                  (let* ((j (+ i 2)))
                    (seq (while (if (< (+ j 1) (nl_rxc_g x 8))
                                    (if (= (nl_rxc_b x j) 58)
                                        (/= (nl_rxc_b x (+ j 1)) 93)
                                      1)
                                  0)
                           (setq j (+ j 1)))
                         (if (< (+ j 1) (nl_rxc_g x 8)) (setq end j) 0)))
                0)
              (if (= c 93) (seq (setq i (+ i 1)) (setq more 0))
                (if (>= end 0)
                    (let* ((j (+ i 2)) (w 0) (mul 1) (len (- end (+ i 2))))
                      (seq
                       (while (if (< j end) (<= len 9) 0)
                         (seq
                          ;; "multibyte" has 9 bytes: the last one is dropped.
                          (if (< (- j (+ i 2)) 8)
                              (seq (setq w (+ w (* mul (nl_rxc_b x j))))
                                   (setq mul (* mul 256)))
                            0)
                          (setq j (+ j 1))))
                       (let* ((bit (nl_rxc_class w len)))
                         (if (< bit 0) (seq (nl_rxc_fail x 7) (setq more 0))
                           (seq (setq classes (logior classes bit))
                                (setq i (+ end 2)))))))
                  (let* ((dc (nl_rxc_dec x i)) (cw (logand dc 7))
                         (d2 (nl_rxc_b x (+ i cw)))
                         (e2 (nl_rxc_b x (+ i (+ cw 1)))))
                    (if (if (= d2 45) (= (+ i (+ cw 1)) (nl_rxc_g x 8)) 0)
                        (seq (nl_rxc_fail x 8) (setq more 0))
                      (if (if (= d2 45) (if (>= e2 0) (/= e2 93) 0) 0)
                          (let* ((de (nl_rxc_dec x (+ i (+ cw 1)))))
                            (seq (nl_rxc_member_range x map (sar dc 3) (sar de 3))
                                 (setq i (+ i (+ cw (+ 1 (logand de 7)))))))
                        (seq (nl_rxc_member_range x map (sar dc 3) (sar dc 3))
                             (setq i (+ i cw)))))))))))
         (if (= (nl_rxc_g x 40) 0)
             (if (= more 1) (nl_rxc_fail x 6)
               (seq (nl_rxc_p x 16 i)
                    (if (/= (logand classes 24) 0) (nl_rxc_p x 224 1) 0)
                    (nl_rxc_node x 5 map (+ neg (+ (* classes 2) (* (ptr-read-u64 map 136) 16777216))))))
           0))))
    ;; Members past ASCII in set node K.
    (defun nl_rxc_hasw (x k) (ptr-read-u64 (nl_rxc_f x k 8) 144))
    (defun nl_rxc_range_at (x map j o)
      (ptr-read-u64 (+ x (+ (nl_rxc_g x 200) (* (+ (ptr-read-u64 map 128) j) 16))) o))
    ;; Standard case equivalents.  Write the START END STEP DELTA records to B
    ;; and answer their number.
    ,@(nelisp-cc-regexp-compile--equiv-defuns)
    (defun nl_rxc_eq_lo (w) (logand w 262143))
    (defun nl_rxc_eq_hi (w) (logand (sar w 18) 262143))
    (defun nl_rxc_eq_step (w) (+ 1 (logand (sar w 36) 1)))
    (defun nl_rxc_eq_delta (w) (- (logand (sar w 37) 1048575) 524288))
    (defun nl_rxc_equiv_table (x)
      (+ x (- (nl_rxc_arena_bytes (nl_rxc_g x 8)) 16384)))
    ;; Load the records once per compilation.
    (defun nl_rxc_equiv_ready (x)
      (seq (if (= (nl_rxc_g x 216) 0)
               (nl_rxc_p x 216 (nl_rxc_equiv_fill (nl_rxc_equiv_table x)))
             0)
           (nl_rxc_g x 216)))
    ;; The next character of the equivalence cycle of C, or C itself.
    (defun nl_rxc_next_equiv (x c)
      (let* ((n (nl_rxc_equiv_ready x)) (tb (nl_rxc_equiv_table x))
             (j 0) (ans c))
        (seq (while (< j n)
               (let* ((w (ptr-read-u64 tb (* j 8))) (lo (nl_rxc_eq_lo w)))
                 (seq (if (if (>= c lo) (<= c (nl_rxc_eq_hi w)) 0)
                          (let* ((step (nl_rxc_eq_step w)) (m lo))
                            (seq (while (< m c) (setq m (+ m step)))
                                 (if (= m c) (setq ans (+ c (nl_rxc_eq_delta w))) 0)
                                 (setq j n)))
                        0)
                      (setq j (+ j 1)))))
             ans)))
    ;; Add the equivalents of the members LO..HI, ASCII images excepted (the
    ;; matcher adds those) and, from ASCII members, any non-ASCII image.
    (defun nl_rxc_images (x lo hi)
      (let* ((n (nl_rxc_equiv_ready x)) (tb (nl_rxc_equiv_table x)) (j 0))
        (while (< j n)
          (let* ((w (ptr-read-u64 tb (* j 8))) (s (nl_rxc_eq_lo w))
                 (e (nl_rxc_eq_hi w)) (step (nl_rxc_eq_step w))
                 (delta (nl_rxc_eq_delta w)) (c s))
            (seq
             (if (if (<= s hi) (>= e lo) 0)
                 (seq (while (< c lo) (setq c (+ c step)))
                      (while (if (<= c e) (<= c hi) 0)
                        (seq (if (if (>= c 128) (>= (+ c delta) 128) 0)
                                 (nl_rxc_addr x (+ c delta) (+ c delta))
                               0)
                             (setq c (+ c step)))))
               0)
             (setq j (+ j 1)))))))
    ;; Close the ranges of set node K under case equivalence.  Cycles have at
    ;; most four members, so three rounds suffice.
    (defun nl_rxc_close_ranges (x k)
      (let* ((map (nl_rxc_f x k 8)) (start (ptr-read-u64 map 128))
             (from start) (round 0))
        (seq
         (while (< round 3)
           (let* ((end (nl_rxc_g x 208)) (j from))
             (seq (while (< j end)
                    (let* ((p (+ x (+ (nl_rxc_g x 200) (* j 16)))))
                      (seq (nl_rxc_images x (ptr-read-u64 p 0) (ptr-read-u64 p 8))
                           (setq j (+ j 1)))))
                  (setq from end)
                  (setq round (+ round 1)))))
         (ptr-write-u64 map 136 (- (nl_rxc_g x 208) start)))))
    ;; The last character of the block without case partners in the standard
    ;; case table that holds C, or -1.
    (defun nl_rxc_uncased_end (c)
      (cond
       ((if (>= c 161) (<= c 169) 0) 169)
       ((if (>= c 171) (<= c 180) 0) 180)
       ((if (>= c 182) (<= c 191) 0) 191)
       ((= c 215) 215)
       ((= c 247) 247)
       ((if (>= c 768) (<= c 836) 0) 836)
       ((if (>= c 3584) (<= c 3711) 0) 3711)
       ((if (>= c 8208) (<= c 8303) 0) 8303)
       ((if (>= c 8592) (<= c 9311) 0) 9311)
       ((if (>= c 9472) (<= c 11007) 0) 11007)
       ((if (>= c 12353) (<= c 12440) 0) 12440)
       ((if (>= c 12445) (<= c 12538) 0) 12538)
       ((if (>= c 12540) (<= c 12543) 0) 12543)
       ((if (>= c 13312) (<= c 19903) 0) 19903)
       ((if (>= c 19968) (<= c 40959) 0) 40959)
       ((if (>= c 44032) (<= c 55203) 0) 55203)
       ((if (>= c 131072) (<= c 195103) 0) 195103)
       ((if (>= c 4194176) (<= c 4194303) 0) 4194303)
       (t -1)))
    ;; The case partners of the members LO..HI of a set under the standard
    ;; table, added as ranges: ASCII letters have their other case.  GNU does
    ;; not let a set holding k or s match KELVIN SIGN or LONG S.
    (defun nl_rxc_partners (x map lo hi)
      (let* ((c lo))
        (seq (while (if (<= c hi) (< c 128) 0)
               (seq (if (= (nl_rxc_alpha c) 1)
                        (let* ((o (if (< c 97) (+ c 32) (- c 32))))
                          (nl_rxc_addr x o o))
                      0)
                    (setq c (+ c 1))))
             (ptr-write-u64 map 136 (- (nl_rxc_g x 208) (ptr-read-u64 map 128))))))
    (defun nl_rxc_fold_ranges (x k)
      (let* ((map (nl_rxc_f x k 8)) (n (ptr-read-u64 map 136)) (j 0))
        (while (< j n)
          (seq (nl_rxc_partners x map (nl_rxc_range_at x map j 0) (nl_rxc_range_at x map j 8))
               (setq j (+ j 1))))))
    ;; How set node K with wide members is emitted: 1 alternatives
    ;; (`nlre--nat-finite-wide-set'), 2 one raw-byte range, 3 character
    ;; runs (opcode 32), 0 unsupported.  Folding is handled only for
    ;; alternatives of characters known to have no case partner.
    (defun nl_rxc_wkind (x k)
      (let* ((map (nl_rxc_f x k 8)) (n (ptr-read-u64 map 136)) (j 0)
             (fold (logand (nl_rxc_g x 48) 2)) (single (if (<= n 32) 1 0))
             (cased 0))
        (if (/= (nl_rxc_cls x k) 0) 0
          (seq
           (while (< j n)
             (let* ((lo (nl_rxc_range_at x map j 0)) (hi (nl_rxc_range_at x map j 8)))
               (seq (if (if (/= lo hi) 1 (> hi 1114111)) (setq single 0) 0)
                    ;; Only single characters decide between the two forms.
                    (if (if (/= fold 0) (if (= lo hi) (if (>= lo 128) (<= lo 1114111) 0) 0) 0)
                        (if (/= (nl_rxc_next_equiv x lo) lo) (setq cased 1) 0)
                      0)
                    (setq j (+ j 1)))))
           (if (if (= single 1)
                   (if (= (nl_rxc_neg x k) 0) (if (= fold 0) 1 (= cased 0)) 0) 0)
               1
             (if (if (= n 1) (>= (nl_rxc_range_at x map 0 0) 4194176) 0) 2
               3))))))
    (defun nl_rxc_gen_alts (x k)
      (let* ((map (nl_rxc_f x k 8)) (n (ptr-read-u64 map 136)) (j 0) (chain 0))
        (seq
         (while (< j n)
           (let* ((c (nl_rxc_range_at x map j 0)) (l (nl_rxc_g x 56))
                  (lastp (if (= (+ j 1) n) 1 0)))
             (seq (if (= lastp 0) (nl_rxc_emit3 x 10 (+ l 3) 0) 0)
                  (if (>= c 128) (seq (nl_rxc_emit2 x 28 c) (nl_rxc_emit2 x c 0))
                    (if (if (/= (logand (nl_rxc_g x 48) 2) 0) (nl_rxc_alpha c) 0)
                        (nl_rxc_emit3 x 2 (logior c 32) (- (logior c 32) 32))
                      (nl_rxc_emit2 x 1 c)))
                  (if (= lastp 0)
                      (seq (nl_rxc_emit2 x 11 chain)
                           (setq chain (- (nl_rxc_g x 56) 1))
                           (nl_rxc_patch x (+ l 2) (nl_rxc_g x 56)))
                    0)
                  (setq j (+ j 1)))))
         (nl_rxc_fixup x chain (nl_rxc_g x 56)))))
    ;; Whether character C is a member of set node K, negation applied.
    (defun nl_rxc_wmember (x k c)
      (if (< c 128) (nl_rxc_member x k c)
        (let* ((map (nl_rxc_f x k 8)) (n (ptr-read-u64 map 136)) (j 0) (hit 0))
          (seq
           (while (if (= hit 0) (< j n) 0)
             (seq (if (if (>= c (nl_rxc_range_at x map j 0))
                          (<= c (nl_rxc_range_at x map j 8)) 0)
                      (setq hit 1) 0)
                  (setq j (+ j 1))))
           (if (= (nl_rxc_neg x k) 1) (- 1 hit) hit)))))
    ;; Insert V into the sorted set of N words at B; answer the new count.
    (defun nl_rxc_bound (b n v)
      (let* ((j 0))
        (seq
         (while (if (< j n) (< (ptr-read-u64 b (* j 8)) v) 0) (setq j (+ j 1)))
         (if (if (< j n) (= (ptr-read-u64 b (* j 8)) v) 0) n
           (let* ((m n))
             (seq (while (> m j)
                    (seq (ptr-write-u64 b (* m 8) (ptr-read-u64 b (* (- m 1) 8)))
                         (setq m (- m 1))))
                  (ptr-write-u64 b (* j 8) v)
                  (+ n 1)))))))
    ;; Sorted disjoint character runs of set node K (`nlre--nat-unicode-set').
    ;; Under folding, give set node K a range list of its own that also holds
    ;; the case partners; answer the old list end.
    (defun nl_rxc_widen (x k)
      (let* ((map (nl_rxc_f x k 8)) (n (ptr-read-u64 map 136)) (j 0)
             (total (nl_rxc_g x 208)))
        (seq
         (while (< j n)
           (seq (nl_rxc_addr x (nl_rxc_range_at x map j 0) (nl_rxc_range_at x map j 8))
                (setq j (+ j 1))))
         (ptr-write-u64 map 128 total)
         (nl_rxc_fold_ranges x k)
         (if (= (nl_rxc_cased x k) 1) (nl_rxc_close_ranges x k) 0)
         total)))
    ;; 1 when a non-ASCII member of set node K may have a case partner.
    (defun nl_rxc_cased (x k)
      (let* ((map (nl_rxc_f x k 8)) (n (ptr-read-u64 map 136)) (j 0) (cased 0))
        (seq
         (while (< j n)
           (let* ((lo (nl_rxc_range_at x map j 0)) (hi (nl_rxc_range_at x map j 8)))
             (seq (if (if (>= hi 128) (< (nl_rxc_uncased_end (if (< lo 128) 128 lo)) hi) 0)
                      (setq cased 1) 0)
                  (setq j (+ j 1)))))
         cased)))
    (defun nl_rxc_runs (x k)
      (let* ((map (nl_rxc_f x k 8)) (start (ptr-read-u64 map 128))
             (n (ptr-read-u64 map 136)) (total (nl_rxc_g x 208)) (j 0)
             (b (+ x (+ (nl_rxc_g x 200) (nl_rxc_range_bytes x))))
             (nb 0) (at 0) (runs 0) (last -2) (slot 0))
        (seq
         (if (nl_rxc_custom x) (nl_rxc_canon_widen x k)
           (if (/= (logand (nl_rxc_g x 48) 2) 0) (nl_rxc_widen x k) 0))
         (setq nb (nl_rxc_bound b nb 0))
         (setq nb (nl_rxc_bound b nb 128))
         (setq nb (nl_rxc_bound b nb 256))
         (setq nb (nl_rxc_bound b nb 1114112))
         (setq nb (nl_rxc_bound b nb 4194176))
         (setq nb (nl_rxc_bound b nb 4194304))
         (while (< j (ptr-read-u64 map 136))
           (seq (setq nb (nl_rxc_bound b nb (nl_rxc_range_at x map j 0)))
                (setq nb (nl_rxc_bound b nb (+ (nl_rxc_range_at x map j 8) 1)))
                (setq j (+ j 1))))
         (nl_rxc_emit x 32)
         (setq slot (nl_rxc_emit x 0))
         (nl_rxc_emit_map x k)
         (while (< (+ at 1) nb)
           (let* ((lo (ptr-read-u64 b (* at 8)))
                  (hi (- (ptr-read-u64 b (* (+ at 1) 8)) 1)))
             (seq (if (if (<= lo hi) (if (<= hi 4194303) (nl_rxc_runmember x k lo) 0) 0)
                      (seq (if (if (> runs 0) (= lo (+ last 1)) 0)
                               (nl_rxc_patch x (- (nl_rxc_g x 56) 1) hi)
                             (seq (nl_rxc_emit2 x lo hi) (setq runs (+ runs 1))))
                           (setq last hi))
                    0)
                  (setq at (+ at 1)))))
         (nl_rxc_patch x slot runs)
         (ptr-write-u64 map 128 start)
         (ptr-write-u64 map 136 n)
         (nl_rxc_p x 208 total))))
;; Under a custom table the matcher indexes the map by the translated
    ;; character.  As in GNU's bitmap, M is in the set when it is the image
    ;; of a member or of a character of one of the classes.
    (defun nl_rxc_cclassbit (x k m)
      (let* ((neg (nl_rxc_neg x k)) (hit (nl_rxc_cmember x k m)) (c 0))
        (seq
         (if (= neg 1) (setq hit (- 1 hit)) 0)
         (while (if (= hit 0) (< c 128) 0)
           (seq (if (if (= c m) 1 (= (nl_rxc_canon x c) m))
                    (setq hit (nl_rxc_inclass_in x (nl_rxc_cls x k) c))
                  0)
                (setq c (+ c 1))))
         (if (= neg 1) (- 1 hit) hit))))
    (defun nl_rxc_emit_classmap (x k)
      (let* ((w 0))
        (seq (while (< w 32)
               (let* ((c (* w 4)) (v 0) (j 3))
                 (seq (while (>= j 0)
                        (seq (setq v (+ (* v 256) (nl_rxc_cclassbit x k (+ c j))))
                             (setq j (- j 1))))
                      (nl_rxc_emit x v)
                      (setq w (+ w 1)))))
             0)))
    ;; Wide members together with classes: opcode 40, [count mask negate
    ;; ASCII-map(32) pairs...].  The matcher asks the classes for characters
    ;; outside the pairs.  As in GNU, no class holds a raw byte, and
    ;; [:unibyte:] holds ASCII only.
    (defun nl_rxc_classwide (x k)
      (let* ((map (nl_rxc_f x k 8)) (start (ptr-read-u64 map 128))
             (n (ptr-read-u64 map 136)) (total (nl_rxc_g x 208)) (j 0)
             (cls (nl_rxc_cls x k))
             (mask (logand cls 3839))
             (slot 0) (count 0))
        (if (= (logand (nl_rxc_g x 48) 1) 0)
            (nl_rxc_unsup x)
          (seq
           (if (nl_rxc_custom x) (nl_rxc_canon_widen x k)
             (if (/= (logand (nl_rxc_g x 48) 2) 0) (nl_rxc_widen x k) 0))
           (if (/= (logand mask 100) 0) (nl_rxc_p x 168 1) 0)
           (if (/= (logand mask 124) 0) (nl_rxc_p x 152 1) 0)
           (nl_rxc_emit x 40)
           (setq slot (nl_rxc_emit x 0))
           (nl_rxc_emit2 x mask (nl_rxc_neg x k))
           (if (nl_rxc_custom x) (nl_rxc_emit_classmap x k) (nl_rxc_emit_map x k))
           (while (< j (ptr-read-u64 map 136))
             (let* ((lo (nl_rxc_range_at x map j 0)) (hi (nl_rxc_range_at x map j 8)))
               (seq (if (>= hi 128)
                        (seq (nl_rxc_emit2 x (if (< lo 128) 128 lo) hi)
                             (setq count (+ count 1)))
                      0)
                    (setq j (+ j 1)))))
           (nl_rxc_patch x slot count)
           (ptr-write-u64 map 128 start)
           (ptr-write-u64 map 136 n)
           (nl_rxc_p x 208 total)))))
    (defun nl_rxc_gen_wide (x k)
      (if (/= (nl_rxc_cls x k) 0) (nl_rxc_classwide x k)
      (let* ((kind (nl_rxc_wkind x k)) (map (nl_rxc_f x k 8)))
        (if (= kind 1) (nl_rxc_gen_alts x k)
          (if (= kind 2)
              (seq (nl_rxc_emit2 x 28 (nl_rxc_range_at x map 0 0))
                   (nl_rxc_emit2 x (nl_rxc_range_at x map 0 8) (nl_rxc_neg x k)))
            (if (= kind 3) (nl_rxc_runs x k) (nl_rxc_unsup x)))))))
    (defun nl_rxc_alpha (c)
      (if (if (>= c 97) (<= c 122) 0) 1 (if (>= c 65) (<= c 90) 0)))
    (defun nl_rxc_cls (x k) (logand (sar (nl_rxc_f x k 16) 1) 262143))
    ;; Whether the ASCII character C is in a class of MASK under the
    ;; standard syntax table.
    (defun nl_rxc_inclass (m c)
      (let* ((digit (if (>= c 48) (<= c 57) 0))
             (upper (if (>= c 65) (<= c 90) 0))
             (lower (if (>= c 97) (<= c 122) 0))
             (alnum (if (= digit 1) 1 (if (= upper 1) 1 lower)))
             (space (if (= c 32) 1 (if (= c 9) 1 (if (= c 10) 1 (if (= c 12) 1 (= c 13))))))
             (word (if (= alnum 1) 1 (if (= c 36) 1 (= c 37))))
             (graph (if (> c 32) (< c 127) 0)))
        (if (if (/= (logand m 1) 0) (if (= upper 1) 1 lower) 0) 1
          (if (if (/= (logand m 2) 0) alnum 0) 1
          (if (if (/= (logand m 4) 0) word 0) 1
          (if (if (/= (logand m 8) 0) upper 0) 1
          (if (if (/= (logand m 16) 0) lower 0) 1
          (if (if (/= (logand m 32) 0) space 0) 1
          (if (if (/= (logand m 64) 0)
                  (if (= graph 1) (= alnum 0) 0) 0) 1
          (if (if (/= (logand m 512) 0) graph 0) 1
          (if (if (/= (logand m 1024) 0) (if (>= c 32) (< c 127) 0) 0) 1
          (if (if (/= (logand m 2048) 0) (if (= c 32) 1 (= c 9)) 0) 1
          (if (if (/= (logand m 4096) 0) digit 0) 1
          (if (if (/= (logand m 8192) 0)
                  (if (= digit 1) 1 (if (if (>= c 65) (<= c 70) 0) 1 (if (>= c 97) (<= c 102) 0))) 0) 1
          (if (/= (logand m 147456) 0) 1
            (if (/= (logand m 32768) 0) (< c 32) 0))))))))))))))))
    ;; With FLAGS bit 2 the syntax codes of the ASCII characters, read from
    ;; the table in force, lie after the arena: they decide [:word:] (mask 4)
    ;; and [:space:] (mask 32).  128 case bytes follow them (bit 0 lowercasep,
    ;; bit 1 uppercasep under the case table in force): they decide [:upper:]
    ;; (mask 8) and [:lower:] (mask 16); folding, either accepts both.
    (defun nl_rxc_inclass_in (x m c)
      (if (= (logand (nl_rxc_g x 48) 4) 0) (nl_rxc_inclass m c)
        (let* ((at (nl_rxc_arena_bytes (nl_rxc_g x 8)))
               (code (ptr-read-u8 (+ x at) c))
               (kind (ptr-read-u8 (+ x (+ at 128)) c))
               (want (if (= (logand m 24) 0) 0
                       ;; Under a custom table the caller goes through the
                       ;; images; a folded class is no longer both cases.
                       (if (= (logand (nl_rxc_g x 48) 10) 2) 3
                         (logior (if (/= (logand m 8) 0) 2 0)
                                 (if (/= (logand m 16) 0) 1 0))))))
          (if (if (/= (logand m 4) 0) (= code 2) 0) 1
            (if (if (/= (logand m 32) 0) (= code 0) 0) 1
              (if (/= (logand kind want) 0) 1
                (nl_rxc_inclass (logand m 1048515) c)))))))
    (defun nl_rxc_member1 (x k c)
      (if (= (ptr-read-u8 (nl_rxc_f x k 8) c) 1) 1
        (nl_rxc_inclass_in x (nl_rxc_cls x k) c)))
    ;; Membership of the ASCII character C in set node K, negation applied.
    (defun nl_rxc_member (x k c)
      (let* ((hit (nl_rxc_member1 x k c)))
        (seq
         (if (if (= hit 0)
                 (if (/= (logand (nl_rxc_g x 48) 2) 0) (nl_rxc_alpha c) 0) 0)
             (setq hit (nl_rxc_member1 x k (if (< c 97) (+ c 32) (- c 32))))
           0)
         (if (/= (logand (nl_rxc_f x k 16) 1) 0) (- 1 hit) hit))))
    ;; [^...] of ASCII members only: the dot-like opcode 24.
    (defun nl_rxc_wideset (x k)
      (if (= (nl_rxc_neg x k) 0) 0
        (if (= (nl_rxc_hasw x k) 0) (= (nl_rxc_cls x k) 0) 0)))
    ;; A set holding only [:nonascii:] (1), [^[:ascii:]] (0), else -1.
    (defun nl_rxc_high (x k)
      (let* ((neg (nl_rxc_neg x k)) (m (nl_rxc_cls x k)))
        (if (/= (sar (nl_rxc_f x k 16) 24) 0) -1
          (if (if (= neg 1) (= m 16384) 0) 0
            (if (if (= neg 0) (= m 65664) 0) 1 -1)))))
    ;; Negated, or with a class that wide characters can be in.
    (defun nl_rxc_uniset (x k)
      (if (= (nl_rxc_neg x k) 1) 1
        (if (/= (nl_rxc_hasw x k) 0) 1 (/= (logand (nl_rxc_cls x k) 200447) 0))))
    ;; A set the matcher runs with opcode 4 and a POSIX mask.
    (defun nl_rxc_posix (x k)
      (if (if (= (nl_rxc_uniset x k) 0) 1 (/= (nl_rxc_hasw x k) 0)) 0
        (if (= (nl_rxc_wideset x k) 1) 0 (< (nl_rxc_high x k) 0))))
    ;; The high word of opcode 4 for set node K.
    (defun nl_rxc_setword (x k)
      (if (= (nl_rxc_posix x k) 0) 0
        (let* ((m (logand (nl_rxc_cls x k) 3839)))
          (seq (if (/= (logand m 100) 0) (nl_rxc_p x 168 1) 0)
               (if (/= (logand m 124) 0) (nl_rxc_p x 152 1) 0)
               (logior 2147483648
                       (logior m (if (= (nl_rxc_neg x k) 1) 1073741824 0)))))))
    ;; Code emission.
    (defun nl_rxc_code (x i) (ptr-read-u64 (+ x (nl_rxc_g x 96)) (* i 8)))
    (defun nl_rxc_patch (x i v) (ptr-write-u64 (+ x (nl_rxc_g x 96)) (* i 8) v))
    (defun nl_rxc_emit (x w)
      (let* ((pc (nl_rxc_g x 56)))
        (if (>= pc 131072) (seq (nl_rxc_fail x 11) pc)
          (seq (nl_rxc_patch x pc w) (nl_rxc_p x 56 (+ pc 1)) pc))))
    (defun nl_rxc_emit2 (x a b) (seq (nl_rxc_emit x a) (nl_rxc_emit x b)))
    (defun nl_rxc_emit3 (x a b c) (seq (nl_rxc_emit2 x a b) (nl_rxc_emit x c)))
    ;; A 32-word ASCII bitmap, one byte per character.
;; A custom case table (FLAGS bit 3): the program keeps pattern characters and
    ;; the matcher translates the text through the table's canon.  Literals are
    ;; opcode 34; sets are runs over the canon images of their members.
    (defun nl_rxc_custom (x) (/= (logand (nl_rxc_g x 48) 8) 0))
    ;; The canon table word lies in the last word of the arena.
    (defun nl_rxc_canon (x c)
      (let* ((v (nl_char_table_get_raw_w
                 (ptr-read-u64 x (- (nl_rxc_arena_bytes (nl_rxc_g x 8)) 8)) c 0)))
        (if (vw-is fixnum v) (vw-fixnum-sar v) c)))
    ;; 1 when the character M does not fit in a byte (GNU CHAR_TO_BYTE_SAFE).
    (defun nl_rxc_wide_image (m) (if (>= m 128) (< m 4194176) 0))
    ;; The operand of opcode 34.  A multibyte pattern (FLAGS bit 4 clear)
    ;; translates every literal.  GNU translates a character of a unibyte
    ;; pattern only when the image fits in a byte, and never a raw byte;
    ;; bit 30 marks a literal which the matcher must not translate either.
    (defun nl_rxc_table_literal (x c)
      (if (= (logand (nl_rxc_g x 48) 16) 0) c
        (if (>= c 128) (+ c 1073741824)
          (if (= (nl_rxc_wide_image (nl_rxc_canon x c)) 1) (+ c 1073741824) c))))
    ;; Append the character M to the range list begun at TOTAL.
    (defun nl_rxc_canon_add (x total m)
      (let* ((end (nl_rxc_g x 208))
             (q (+ x (+ (nl_rxc_g x 200) (* (- end 1) 16)))))
        (if (if (> end total)
                (if (>= m (ptr-read-u64 q 0)) (<= m (+ (ptr-read-u64 q 8) 1)) 0) 0)
            (if (> m (ptr-read-u64 q 8)) (ptr-write-u64 q 8 m) 0)
          (nl_rxc_addr x m m))))
    ;; Point set node K at a new range list holding the canon images of its
    ;; members.  As GNU does, a member also stays itself when its image
    ;; differs and either it is past ASCII or the image does not fit in a
    ;; byte.  More than 4000 ranges is unsupported.
    (defun nl_rxc_canon_widen (x k)
      (let* ((map (nl_rxc_f x k 8)) (start (ptr-read-u64 map 128))
             (n (ptr-read-u64 map 136)) (total (nl_rxc_g x 208)) (j 0))
        (seq
         (while (< j n)
           (let* ((p (+ x (+ (nl_rxc_g x 200) (* (+ start j) 16))))
                  (c (ptr-read-u64 p 0)) (hi (ptr-read-u64 p 8)))
             (seq (while (<= c hi)
                    ;; Raw characters are never translated.
                    (let* ((m (if (>= c 4194176) c (nl_rxc_canon x c))))
                      (seq (nl_rxc_canon_add x total m)
                           (if (if (= m c) 0 (if (>= c 128) 1 (= (nl_rxc_wide_image m) 1)))
                               (nl_rxc_canon_add x total c)
                             0)
                           (setq c (+ c 1)))))
                  (setq j (+ j 1)))))
         (ptr-write-u64 map 128 total)
         (ptr-write-u64 map 136 (- (nl_rxc_g x 208) total))
         total)))
    ;; Membership of the translated character C, negation applied.
    (defun nl_rxc_cmember (x k c)
      (let* ((map (nl_rxc_f x k 8)) (n (ptr-read-u64 map 136)) (j 0) (hit 0))
        (seq
         (while (if (= hit 0) (< j n) 0)
           (seq (if (if (>= c (nl_rxc_range_at x map j 0))
                        (<= c (nl_rxc_range_at x map j 8)) 0)
                    (setq hit 1) 0)
                (setq j (+ j 1))))
         (if (= (nl_rxc_neg x k) 1) (- 1 hit) hit))))
    (defun nl_rxc_runmember (x k c)
      (if (nl_rxc_custom x) (nl_rxc_cmember x k c) (nl_rxc_wmember x k c)))
    (defun nl_rxc_mapbit (x k c)
      ;; The map is indexed by the raw subject byte: under a custom table
      ;; test its translation, as GNU does.
      (if (nl_rxc_custom x) (nl_rxc_cmember x k (nl_rxc_canon x c)) (nl_rxc_member x k c)))
    (defun nl_rxc_emit_map (x k)
      (let* ((w 0))
        (seq (while (< w 32)
               (let* ((c (* w 4)) (v 0) (j 3))
                 (seq (while (>= j 0)
                        (seq (setq v (+ (* v 256) (nl_rxc_mapbit x k (+ c j))))
                             (setq j (- j 1))))
                      (nl_rxc_emit x v)
                      (setq w (+ w 1)))))
             0)))
    (defun nl_rxc_newloop (x)
      (let* ((n (nl_rxc_g x 64)))
        (seq (nl_rxc_p x 64 (+ n 1)) (+ (* 2 (nl_rxc_g x 120)) n))))
    (defun nl_rxc_neg (x k) (logand (nl_rxc_f x k 16) 1))
    ;; Number of program words of a single-character node, 0 if it has none.
    (defun nl_rxc_atomlen (x k)
      (let* ((tag (nl_rxc_f x k 0)))
        (if (if (nl_rxc_custom x) (if (= tag 1) 1 (= tag 5)) 0) 0
        (if (= tag 1)
            (if (>= (nl_rxc_f x k 8) 128) 0
              (if (if (/= (logand (nl_rxc_g x 48) 2) 0)
                      (nl_rxc_alpha (nl_rxc_f x k 8)) 0)
                  3 2))
          (if (= tag 5)
              (if (if (= (nl_rxc_wideset x k) 1) 1 (/= (nl_rxc_hasw x k) 0)) 0
                (if (< (nl_rxc_high x k) 0) 34 0))
            (if (= tag 27) 3 0))))))
    (defun nl_rxc_emit_atom (x k)
      (let* ((c (nl_rxc_f x k 8)))
        (if (= (nl_rxc_f x k 0) 5)
            (seq (nl_rxc_emit2 x 4 (nl_rxc_setword x k)) (nl_rxc_emit_map x k))
          (if (= (nl_rxc_f x k 0) 27) (nl_rxc_category x k)
          (if (= (nl_rxc_atomlen x k) 3)
              (nl_rxc_emit3 x 2 (logior c 32) (- (logior c 32) 32))
            (nl_rxc_emit2 x 1 c))))))
    (defun nl_rxc_category (x k)
      (seq (nl_rxc_p x 136 1)
           (nl_rxc_emit3 x 30 (nl_rxc_f x k 8) (nl_rxc_f x k 16))))
    (defun nl_rxc_repeat (x k mn mx)
      (if (= (nl_rxc_f x k 0) 27)
          (seq (nl_rxc_p x 136 1) (nl_rxc_emit3 x 31 mn mx)
               (nl_rxc_emit2 x (nl_rxc_f x k 8) (nl_rxc_f x k 16)))
        (seq (nl_rxc_emit3 x 15 mn mx) (nl_rxc_emit_atom x k))))
    (defun nl_rxc_star (x k lazy)
      (let* ((l1 (nl_rxc_g x 56)) (r (nl_rxc_newloop x))
             (exit-a (+ l1 (if (= lazy 1) 1 2))) (exit-b 0))
        (seq
         (nl_rxc_emit3 x 10 0 0)
         (nl_rxc_patch x (+ l1 (if (= lazy 1) 2 1)) (+ l1 3))
         (nl_rxc_emit2 x 12 r)
         (nl_rxc_gen x k)
         (nl_rxc_emit3 x 13 r 0)
         (setq exit-b (- (nl_rxc_g x 56) 1))
         (nl_rxc_emit2 x 11 l1)
         (nl_rxc_patch x exit-a (nl_rxc_g x 56))
         (nl_rxc_patch x exit-b (nl_rxc_g x 56)))))
    (defun nl_rxc_opt (x k lazy)
      (let* ((l1 (nl_rxc_g x 56)))
        (seq
         (nl_rxc_emit3 x 10 0 0)
         (nl_rxc_patch x (+ l1 (if (= lazy 1) 2 1)) (+ l1 3))
         (nl_rxc_gen x k)
         (nl_rxc_patch x (+ l1 (if (= lazy 1) 1 2)) (nl_rxc_g x 56)))))
    ;; Fixup addresses are chained through the unpatched operands.
    (defun nl_rxc_fixup (x chain v)
      (seq (while (/= chain 0)
             (let* ((n (nl_rxc_code x chain)))
               (seq (nl_rxc_patch x chain v) (setq chain n))))
           0))
    (defun nl_rxc_bounded (x k extra)
      (if (> extra 16) (nl_rxc_counted x k extra)
        (let* ((r (nl_rxc_newloop x)) (chain 0) (i 0))
          (seq
           (while (< i extra)
             (let* ((l (nl_rxc_g x 56)))
               (seq (nl_rxc_emit3 x 10 (+ l 3) chain)
                    (setq chain (+ l 2))
                    (nl_rxc_emit2 x 12 r)
                    (nl_rxc_gen x k)
                    (if (< (+ i 1) extra)
                        (seq (nl_rxc_emit3 x 13 r chain)
                             (setq chain (- (nl_rxc_g x 56) 1)))
                      0)
                    (setq i (+ i 1)))))
           (nl_rxc_fixup x chain (nl_rxc_g x 56))))))
    (defun nl_rxc_counted (x k extra)
      (let* ((r (nl_rxc_newloop x)) (c (nl_rxc_newloop x))
             (top 0) (exit-a 0) (exit-b 0))
        (seq
         (nl_rxc_emit2 x 36 c)
         (setq top (nl_rxc_g x 56))
         (nl_rxc_emit3 x 37 c extra)
         (setq exit-a (nl_rxc_emit x 0))
         (nl_rxc_emit2 x 12 r)
         (nl_rxc_gen x k)
         (nl_rxc_emit3 x 13 r 0)
         (setq exit-b (- (nl_rxc_g x 56) 1))
         (nl_rxc_emit2 x 11 top)
         (nl_rxc_patch x exit-a (nl_rxc_g x 56))
         (nl_rxc_patch x exit-b (nl_rxc_g x 56)))))
    ;; COUNT copies of child K (an interval's lower bound).
    (defun nl_rxc_times (x k count)
      (if (> count 16)
          (let* ((c (nl_rxc_newloop x)) (top 0))
            (seq (nl_rxc_emit2 x 36 c)
                 (setq top (nl_rxc_g x 56))
                 (nl_rxc_gen x k)
                 (nl_rxc_emit2 x 38 c)
                 (nl_rxc_emit2 x count top)))
        (seq (while (> count 0)
               (seq (nl_rxc_gen x k) (setq count (- count 1))))
             0)))
    ;; Stack of open and closed group numbers: 256 bytes of open flags,
    ;; then one child node per closed group.
    (defun nl_rxc_grp (x g) (+ x (+ (nl_rxc_g x 160) (* g 8))))
    (defun nl_rxc_wide (x k)
      (let* ((tag (nl_rxc_f x k 0)) (a (nl_rxc_f x k 8)))
        (if (= tag 1) (>= a 128)
          (if (if (= tag 2) 1 (if (= tag 6) 1 (= tag 10))) 1
            (if (= tag 5) (nl_rxc_uniset x k)
              (if (= tag 27) 1
              (if (= tag 12)
                  (let* ((tg (ptr-read-u64 (nl_rxc_grp x a) 0)))
                    (if (= tg 0) 0 (nl_rxc_wide x tg)))
                (if (= tag 16) (nl_rxc_wide x (nl_rxc_f x k 16))
                  (if (if (= tag 17) 1 (= tag 18))
                      (let* ((w 0))
                        (seq (while (if (= w 0) (/= a 0) 0)
                               (seq (setq w (nl_rxc_wide x a))
                                    (setq a (nl_rxc_f x a 24))))
                             w))
                    (if (>= tag 19) (nl_rxc_wide x a) 0))))))))))
    ;; Byte width bound of a short literal node, -1 when unknown.
    (defun nl_rxc_width (x k)
      (let* ((tag (nl_rxc_f x k 0)) (a (nl_rxc_f x k 8)))
        (if (= tag 1)
            (if (>= a 128) -1
              (if (= (logand (nl_rxc_g x 48) 2) 0) 1
                (if (if (= (logior a 32) 107) 1 (= (logior a 32) 115)) 3 1)))
          (if (= tag 17)
              (let* ((w 0))
                (seq (while (if (>= w 0) (/= a 0) 0)
                       (let* ((p (nl_rxc_width x a)))
                         (seq (setq w (if (< p 0) -1 (+ w p)))
                              (setq a (nl_rxc_f x a 24)))))
                     w))
            (if (= tag 18)
                (let* ((w 0))
                  (seq (while (if (>= w 0) (/= a 0) 0)
                         (let* ((p (nl_rxc_width x a)))
                           (seq (setq w (if (< p 0) -1 (if (> p w) p w)))
                                (setq a (nl_rxc_f x a 24)))))
                       w))
              (if (= tag 16) (nl_rxc_width x (nl_rxc_f x k 16))
                (if (if (= tag 23) 1 (= tag 24)) (nl_rxc_width x a)
                  (if (= tag 26)
                      ;; Copies of a repeated atom each add their width.
                      (let* ((p (nl_rxc_width x a)))
                        (if (< p 0) -1 (* p (nl_rxc_f x k 16))))
                    -1))))))))
    ;; Scan the node chain K for a required punctuation byte.  W is the
    ;; width before it.  Answers BYTE*256+WIDTH, 0 for none, or -W-1 when the
    ;; chain was consumed and the scan goes on.
    (defun nl_rxc_inner (x k w)
      (let* ((res 0) (run 1))
        (seq
         (while (if (= run 1) (if (/= k 0) (< w 24) 0) 0)
           (let* ((r (nl_rxc_inner1 x k w)))
             (seq (if (< r 0) (setq w (- -1 r))
                    (seq (setq res r) (setq run 0)))
                  (setq k (nl_rxc_f x k 24)))))
         (if (= run 1) (- -1 w) res))))
    (defun nl_rxc_inner1 (x k w)
      (let* ((tag (nl_rxc_f x k 0)) (a (nl_rxc_f x k 8)))
        (if (= tag 17) (nl_rxc_inner x a w)
          (if (= tag 16) (nl_rxc_inner1 x (nl_rxc_f x k 16) w)
            (if (= tag 26)
                (let* ((n (nl_rxc_f x k 16)) (r (- -1 w)))
                  (seq (while (if (> n 0) (if (< r 0) (< (- -1 r) 24) 0) 0)
                         (seq (setq r (nl_rxc_inner1 x a (- -1 r)))
                              (setq n (- n 1))))
                       r))
              (if (if (= tag 1)
                      (if (> w 0)
                          (if (>= a 33) (if (< a 127) (= (nl_rxc_alpha a) 0) 0) 0)
                        0)
                    0)
                  (+ (* a 256) (+ w 1))
                (let* ((p (nl_rxc_width x k)))
                  (if (< p 0) 0 (- -1 (+ w p))))))))))
    (defun nl_rxc_chain (x k)
      (seq
       (while (/= k 0)
         (seq
          (if (if (nl_rxc_custom x) 0 (if (= (nl_rxc_f x k 0) 8) 1 (= (nl_rxc_f x k 0) 9)))
              (let* ((r (nl_rxc_inner x (nl_rxc_f x k 24) 0)))
                (if (> r 0) (nl_rxc_emit3 x 23 (sar r 8) (logand r 255)) 0))
            0)
          (nl_rxc_gen x k)
          (setq k (nl_rxc_f x k 24))))
       0))
    ;; `nlre--nat-emit-char' without the standard-fold case cycles.
    (defun nl_rxc_emit_char (x c)
      (if (= (logand (nl_rxc_g x 48) 1) 0)
          (let* ((w 0))
            (seq (nl_rxc_emit2 x 32 1)
                 (while (< w 32) (seq (nl_rxc_emit x 0) (setq w (+ w 1))))
                 (nl_rxc_emit2 x (+ c 4194048) (+ c 4194048))))
        (if (if (/= (nl_rxc_g x 136) 0)
                (if (<= c 1114111)
                    (if (if (< c 55296) 1 (> c 57343)) (nl_rxc_suffix x) 0)
                  0)
              0)
            (seq (nl_rxc_p x 176 1) (nl_rxc_utf8 x c))
          (if (nl_rxc_cycle_p x c) (nl_rxc_emit_cycle x c)
            (if (nl_rxc_plain_cycle x c) (seq (nl_rxc_p x 176 1) (nl_rxc_utf8 x c))
              (seq (if (/= (logand (nl_rxc_g x 48) 2) 0) (nl_rxc_p x 136 1) 0)
                   (nl_rxc_emit2 x 34 c)))))))
    ;; Whether the literal C is spelt as byte literals under folding: the
    ;; standard cycle is known and C is a scalar value.
    (defun nl_rxc_plain_cycle (x c)
      (if (= (logand (nl_rxc_g x 48) 2) 0) 0
        (if (/= (nl_rxc_g x 136) 0) 0
          (if (> c 1114111) 0 (if (< c 55296) 1 (> c 57343))))))
    (defun nl_rxc_cycle_p (x c)
      (if (nl_rxc_plain_cycle x c) (/= (nl_rxc_next_equiv x c) c) 0))
    ;; Member number I of the cycle that starts at C.
    (defun nl_rxc_cycle_at (x c i)
      (seq (while (> i 0)
             (seq (setq c (nl_rxc_next_equiv x c)) (setq i (- i 1))))
           c))
    ;; The alternatives of the cycle of C, the last equivalent first.
    (defun nl_rxc_emit_cycle (x c)
      (let* ((other (nl_rxc_next_equiv x c)) (i 1) (chain 0))
        (seq
         (while (if (/= other c) (< i 32) 0)
           (seq (setq other (nl_rxc_next_equiv x other)) (setq i (+ i 1))))
         (setq i (- i 1))
         (while (>= i 0)
           (let* ((m (nl_rxc_cycle_at x c i)) (l (nl_rxc_g x 56)))
             (seq (if (> i 0) (nl_rxc_emit3 x 10 (+ l 3) 0) 0)
                  (nl_rxc_emit2 x (if (< m 128) 1 34) m)
                  (if (> i 0)
                      (seq (nl_rxc_emit2 x 11 chain)
                           (setq chain (- (nl_rxc_g x 56) 1))
                           (nl_rxc_patch x (+ l 2) (nl_rxc_g x 56)))
                    0)
                  (setq i (- i 1)))))
         (nl_rxc_fixup x chain (nl_rxc_g x 56)))))
    (defun nl_rxc_utf8 (x c)
      (if (< c 2048)
          (seq (nl_rxc_emit2 x 1 (logior 192 (sar c 6)))
               (nl_rxc_emit2 x 1 (logior 128 (logand c 63))))
        (if (< c 65536)
            (seq (nl_rxc_emit2 x 1 (logior 224 (sar c 12)))
                 (nl_rxc_emit2 x 1 (logior 128 (logand (sar c 6) 63)))
                 (nl_rxc_emit2 x 1 (logior 128 (logand c 63))))
          (seq (nl_rxc_emit2 x 1 (logior 240 (sar c 18)))
               (nl_rxc_emit2 x 1 (logior 128 (logand (sar c 12) 63)))
               (nl_rxc_emit2 x 1 (logior 128 (logand (sar c 6) 63)))
               (nl_rxc_emit2 x 1 (logior 128 (logand c 63)))))))
    (defun nl_rxc_gen (x k)
      (let* ((tag (nl_rxc_f x k 0)) (a (nl_rxc_f x k 8)) (b (nl_rxc_f x k 16)))
        (if (if (nl_rxc_custom x) (if (= tag 1) 1 (= tag 5)) 0)
            (if (= tag 1) (nl_rxc_emit2 x 34 (nl_rxc_table_literal x a))
              (if (= (nl_rxc_cls x k) 0) (nl_rxc_runs x k) (nl_rxc_classwide x k)))
        (if (= tag 1)
            (if (< a 128) (nl_rxc_emit_atom x k)
              (nl_rxc_emit_char x a))
          (if (if (= tag 5) (/= (nl_rxc_hasw x k) 0) 0) (nl_rxc_gen_wide x k)
          (if (= tag 5)
              (if (= (nl_rxc_wideset x k) 1)
                  (seq (nl_rxc_emit x 24) (nl_rxc_emit_map x k))
                (if (>= (nl_rxc_high x k) 0) (nl_rxc_emit2 x 27 (nl_rxc_high x k))
                  (nl_rxc_emit_atom x k)))
            (if (= tag 2)
                (let* ((w 0))
                  (seq (nl_rxc_emit x 24)
                       (nl_rxc_emit x 16843009) (nl_rxc_emit x 16843009)
                       (nl_rxc_emit x 16777473)
                       (while (< w 29) (seq (nl_rxc_emit x 16843009) (setq w (+ w 1))))
                       0))
              (nl_rxc_gen2 x k tag a b))))))))
    (defun nl_rxc_gen2 (x k tag a b)
      (if (= tag 15) (nl_rxc_emit x 39)
      (if (= tag 3) (nl_rxc_emit x 5)
        (if (= tag 4) (nl_rxc_emit x 6)
          (if (= tag 13) (nl_rxc_emit x 7)
            (if (= tag 14) (nl_rxc_emit x 8)
              (if (if (>= tag 7) (<= tag 9) 0)
                  (seq (nl_rxc_p x 144 1)
                       (nl_rxc_emit x (+ (if (= tag 8) 16 (if (= tag 7) 18 20)) a)))
                (if (if (= tag 6) 1 (= tag 10))
                    (let* ((neg (if (= tag 6) a b))
                           (m (if (= tag 6) 4 (nl_rxc_mask a))))
                      (seq (nl_rxc_p x 152 1) (nl_rxc_p x 192 1) (nl_rxc_emit3 x 22 m neg)))
                  (nl_rxc_gen3 x k tag a b)))))))))
    ;; `nlre--syntax-designators': " .w_()'\"$\\/<>@!|".
    (defun nl_rxc_mask (c)
      (let* ((c (if (= c 45) 32 c)))
        (if (= c 32) 1 (if (= c 46) 2 (if (= c 119) 4 (if (= c 95) 8
          (if (= c 40) 16 (if (= c 41) 32 (if (= c 39) 64 (if (= c 34) 128
            (if (= c 36) 256 (if (= c 92) 512 (if (= c 47) 1024
              (if (= c 60) 2048 (if (= c 62) 4096 (if (= c 64) 8192
                (if (= c 33) 16384 (if (= c 124) 32768 0))))))))))))))))))
    (defun nl_rxc_gen3 (x k tag a b)
      (if (= tag 17) (nl_rxc_chain x a)
        (if (= tag 18)
            (let* ((chain 0))
              (seq
               (while (/= a 0)
                 (if (/= (nl_rxc_f x a 24) 0)
                     (let* ((l (nl_rxc_g x 56)))
                       (seq (nl_rxc_emit3 x 10 (+ l 3) 0)
                            (nl_rxc_gen x a)
                            (nl_rxc_emit2 x 11 chain)
                            (setq chain (- (nl_rxc_g x 56) 1))
                            (nl_rxc_patch x (+ l 2) (nl_rxc_g x 56))
                            (setq a (nl_rxc_f x a 24))))
                   (seq (nl_rxc_gen x a) (setq a 0))))
               (nl_rxc_fixup x chain (nl_rxc_g x 56))))
          (if (= tag 16)
              (if (if (< a 1) 1 (>= a (nl_rxc_g x 120))) (nl_rxc_unsup x)
                (let* ((open (+ x (+ (nl_rxc_g x 160) (+ 2048 a))))
                       (was (ptr-read-u8 open 0)))
                  (seq (nl_rxc_emit2 x 9 (* 2 a))
                       (ptr-write-u8 open 0 1)
                       (nl_rxc_gen x b)
                       (ptr-write-u8 open 0 was)
                       (nl_rxc_emit2 x 9 (+ 1 (* 2 a)))
                       (if (/= (logand (nl_rxc_g x 48) 2) 0)
                           (ptr-write-u64 (nl_rxc_grp x a) 0 b) 0))))
            (if (= tag 12)
                (seq
                 (if (= (ptr-read-u8 (+ x (+ (nl_rxc_g x 160) (+ 2048 a))) 0) 1)
                     (nl_rxc_fail x 10) 0)
                 (if (if (/= (logand (nl_rxc_g x 48) 2) 0) (nl_rxc_wide x k) 0)
                     (nl_rxc_p x 136 1) 0)
                 (nl_rxc_emit2 x 14 a))
              (if (= tag 26) (nl_rxc_times x a b)
                (if (= tag 27) (nl_rxc_category x k)
                  (nl_rxc_quant x tag a b))))))))
    (defun nl_rxc_dotlike (x k)
      (let* ((tag (nl_rxc_f x k 0)))
        (if (= tag 2) 1
          (if (if (= tag 5) (if (nl_rxc_custom x) 0 (= (nl_rxc_f x k 16) 16777217)) 0)
              (let* ((map (nl_rxc_f x k 8)) (c 0) (ok 1))
                (seq (while (< c 128)
                       (seq (if (= (ptr-read-u8 map c) (if (= c 10) 1 0)) 0 (setq ok 0))
                            (setq c (+ c 1))))
                     ok))
            0))))
    ;; 1 when node K is a set emitted as character runs.
    (defun nl_rxc_runs_p (x k)
      (if (if (nl_rxc_custom x) (= (nl_rxc_f x k 0) 5) 0) (= (nl_rxc_cls x k) 0)
        (if (if (= (nl_rxc_f x k 0) 5) (/= (nl_rxc_hasw x k) 0) 0)
            (= (nl_rxc_wkind x k) 3) 0)))
    (defun nl_rxc_quant (x tag a b)
      (if (if (= tag 19) (nl_rxc_dotlike x a) 0) (nl_rxc_emit x 25)
      (if (if (if (= tag 19) 1 (= tag 21)) (nl_rxc_runs_p x a) 0)
          (seq (nl_rxc_emit3 x 33 (if (= tag 19) 0 1) 4294967295)
               (nl_rxc_runs x a))
        (if (if (= tag 19) 1 (= tag 21))
            (if (> (nl_rxc_atomlen x a) 0)
                (nl_rxc_repeat x a (if (= tag 19) 0 1) 4294967295)
              (seq (if (= tag 21) (nl_rxc_gen x a) 0)
                   (nl_rxc_star x a 0)))
          (if (= tag 23)
              (if (> (nl_rxc_atomlen x a) 0) (nl_rxc_repeat x a 0 1)
                (nl_rxc_opt x a 0))
            (if (= tag 20) (nl_rxc_star x a 1)
              (if (= tag 22) (seq (nl_rxc_gen x a) (nl_rxc_star x a 1))
                (if (= tag 24) (nl_rxc_opt x a 1)
                  (if (= tag 25)
                      (if (> (nl_rxc_atomlen x a) 0) (nl_rxc_repeat x a 0 b)
                        (nl_rxc_bounded x a b))
                    (nl_rxc_unsup x))))))))))
    ;; First map.  FM is 128 bytes; answer 1 when node K can be empty.
    (defun nl_rxc_fill (fm)
      (let* ((c 0))
        (seq (while (< c 128) (seq (ptr-write-u8 fm c 1) (setq c (+ c 1)))) 0)))
    ;; The ASCII members of the cycle of the wide literal C, in both cases.
    (defun nl_rxc_first_cycle (x c fm)
      (if (= (logand (nl_rxc_g x 48) 1) 0) (nl_rxc_fill fm)
        (let* ((other (nl_rxc_next_equiv x c)) (steps 0))
          (seq (while (if (/= other c) (< steps 32) 0)
                 (seq (if (< other 128)
                          (seq (ptr-write-u8 fm other 1)
                               (if (= (nl_rxc_alpha other) 1)
                                   (ptr-write-u8 fm (if (<= other 90) (+ other 32) (- other 32)) 1)
                                 0))
                        0)
                      (setq other (nl_rxc_next_equiv x other))
                      (setq steps (+ steps 1))))
               (if (>= steps 32) (nl_rxc_fill fm) 0)))))
    (defun nl_rxc_first (x k fm)
      (let* ((tag (nl_rxc_f x k 0)) (a (nl_rxc_f x k 8)) (c 0))
        (if (= tag 1)
            (seq
             (if (>= a 128)
                 (if (/= (logand (nl_rxc_g x 48) 2) 0) (nl_rxc_first_cycle x a fm) 0)
               (seq (ptr-write-u8 fm a 1)
                    (if (if (/= (logand (nl_rxc_g x 48) 2) 0) (nl_rxc_alpha a) 0)
                        (ptr-write-u8 fm (if (<= a 90) (+ a 32) (- a 32)) 1)
                      0)))
             0)
          (if (= tag 2)
              (seq (while (< c 128)
                     (seq (if (= c 10) 0 (ptr-write-u8 fm c 1)) (setq c (+ c 1))))
                   0)
            (if (= tag 5)
                (seq (while (< c 128)
                       (seq (if (= (nl_rxc_member x k c) 1) (ptr-write-u8 fm c 1) 0)
                            (setq c (+ c 1))))
                     0)
              (if (if (= tag 6) 1 (= tag 10)) (seq (nl_rxc_fill fm) 0)
                (if (= tag 27) (seq (nl_rxc_p x 184 1) (nl_rxc_fill fm) 0)
                  (nl_rxc_first2 x k fm tag a))))))))
    (defun nl_rxc_first2 (x k fm tag a)
      (if (if (= tag 3) 1 (if (= tag 4) 1 (if (= tag 13) 1 (if (if (= tag 14) 1 (= tag 15)) 1
            (if (>= tag 7) (<= tag 9) 0))))) 1
        (if (= tag 17) (nl_rxc_firstseq x a fm)
          (if (= tag 18)
              (let* ((n 0))
                (seq (while (/= a 0)
                       (seq (if (= (nl_rxc_first x a fm) 1) (setq n 1) 0)
                            (setq a (nl_rxc_f x a 24))))
                     n))
            (if (= tag 16) (nl_rxc_first x (nl_rxc_f x k 16) fm)
              (if (= tag 12) (seq (nl_rxc_fill fm) 1)
                (if (if (= tag 21) 1 (if (= tag 22) 1 (= tag 26)))
                    (nl_rxc_first x a fm)
                  (seq (nl_rxc_first x a fm) 1))))))))
    (defun nl_rxc_firstseq (x k fm)
      (let* ((n 1))
        (seq (while (if (= n 1) (/= k 0) 0)
               (seq (setq n (nl_rxc_first x k fm)) (setq k (nl_rxc_f x k 24))))
             n)))
    ;; `nlre--first-map-fill': every start of node K is a known ASCII set.
    (defun nl_rxc_proof (x k)
      (let* ((tag (nl_rxc_f x k 0)) (a (nl_rxc_f x k 8)))
        (if (= tag 1) (< a 128)
          (if (= tag 5)
              (if (if (= (nl_rxc_neg x k) 0) (= (nl_rxc_hasw x k) 0) 0)
                  (= (nl_rxc_cls x k) 0) 0)
            (if (= tag 16) (nl_rxc_proof x (nl_rxc_f x k 16))
              (if (if (= tag 21) 1 (if (= tag 22) 1 (= tag 26)))
                  (nl_rxc_proof x a)
                (if (= tag 17)
                    (seq (while (if (= a 0) 0
                                  (if (if (= (nl_rxc_f x a 0) 3) 1 (if (= (nl_rxc_f x a 0) 4) 1
                                        (if (= (nl_rxc_f x a 0) 13) 1 (if (if (= (nl_rxc_f x a 0) 14) 1 (= (nl_rxc_f x a 0) 15)) 1
                                          (if (>= (nl_rxc_f x a 0) 7) (<= (nl_rxc_f x a 0) 9) 0)))))
                                      1 0))
                           (setq a (nl_rxc_f x a 24)))
                         (if (= a 0) 0 (nl_rxc_proof x a)))
                  (if (= tag 18)
                      (let* ((ok 1))
                        (seq (while (if (= ok 1) (/= a 0) 0)
                               (seq (setq ok (if (= (nl_rxc_f x a 8) 0) 0
                                               (nl_rxc_proof x a)))
                                    (setq a (nl_rxc_f x a 24))))
                             ok))
                    0))))))))
    (defun nl_rxc_ascii_start (x k)
      (let* ((tag (nl_rxc_f x k 0)) (a (nl_rxc_f x k 8))
             (fold (logand (nl_rxc_g x 48) 2)))
        (if (= tag 1)
            (if (>= a 128) 0
              (if (= fold 0) 1
                (if (= (logior a 32) 107) 0 (/= (logior a 32) 115))))
          (if (if (= tag 5) (= (nl_rxc_neg x k) 0) 0)
              (if (if (= (nl_rxc_cls x k) 0) (/= (nl_rxc_hasw x k) 0) 1) 0
                (if (= fold 0) 1
                  (if (= (nl_rxc_member x k 107) 0)
                      (= (nl_rxc_member x k 115) 0) 0)))
            (if (= tag 26) (nl_rxc_ascii_start x a) 0)))))
    (defun nl_rxc_bol_start (x k)
      (if (if (= k 0) 1 (/= (nl_rxc_f x k 0) 3)) 0
        (seq
         (setq k (nl_rxc_f x k 24))
         (while (if (= k 0) 0
                  (if (if (= (nl_rxc_f x k 0) 19) 1 (if (= (nl_rxc_f x k 0) 20) 1
                        (if (>= (nl_rxc_f x k 0) 23) (<= (nl_rxc_f x k 0) 25) 0)))
                      (nl_rxc_ascii_start x (nl_rxc_f x k 8))
                    0))
           (setq k (nl_rxc_f x k 24)))
         (if (= k 0) 0
           (nl_rxc_ascii_start
            x (if (if (= (nl_rxc_f x k 0) 21) 1 (= (nl_rxc_f x k 0) 22))
                  (nl_rxc_f x k 8) k))))))
    ;; Literal probe: up to three leading ASCII literals, or a suffix before
    ;; an absolute end.  Ring holds the last literals seen.
    ;; The ASCII literal node K stands for, or -1.
    (defun nl_rxc_litc (x k)
      (if (= k 0) -1
        (if (= (nl_rxc_f x k 0) 26) (nl_rxc_litc x (nl_rxc_f x k 8))
          (if (= (nl_rxc_f x k 0) 1)
              (if (< (nl_rxc_f x k 8) 128) (nl_rxc_f x k 8) -1)
            -1))))
    (defun nl_rxc_probe (x k)
      (let* ((fold (logand (nl_rxc_g x 48) 2))
             (bytes 0) (count 0) (shift 1) (last 0) (p k) (run 0) (suffix 0)
             (more 1))
        (seq
         (while (/= p 0) (seq (setq last p) (setq p (nl_rxc_f x p 24))))
         (if (if (= last 0) 0 (= (nl_rxc_f x last 0) 14)) (setq suffix 1) 0)
         (setq run k)
         (if (= suffix 0)
             (if (if (= k 0) 0 (if (= (nl_rxc_f x k 0) 13) 1 (= (nl_rxc_f x k 0) 3)))
                 (setq run (nl_rxc_f x k 24)) 0)
           0)
         (while (if (= more 1) (< count 3) 0)
           (let* ((node run) (prev 0) (c -1) (times 1))
             (seq
              ;; A suffix walks backward from the end by rescanning.
              (if (= suffix 1)
                  (let* ((q k))
                    (seq (while (/= q last) (seq (setq prev q) (setq q (nl_rxc_f x q 24))))
                         (setq node prev)))
                0)
              (setq c (nl_rxc_litc x node))
              (if (< c 0) (setq more 0)
                (seq
                 (if (if (/= fold 0) (if (>= c 65) (<= c 90) 0) 0)
                     (setq c (+ c 32)) 0)
                 (if (= (nl_rxc_f x node 0) 26) (setq times (nl_rxc_f x node 16)) 0)
                 (while (if (> times 0) (< count 3) 0)
                   (seq (if (= suffix 1)
                            (seq (setq bytes (+ bytes (* c shift)))
                                 (setq shift (* shift 256)))
                          (setq bytes (+ (* 256 bytes) c)))
                        (setq count (+ count 1))
                        (setq times (- times 1))))
                 (if (= suffix 1) (setq last node)
                   (setq run (nl_rxc_f x run 24)))))))))
         (if (if (> count 1) 1 (if (= suffix 1) (> count 0) 0))
             (+ bytes (+ (* count 16777216) (if (= suffix 1) 67108864 0)))
           0)))
    (defun nl_rxc_word (out i v)
      (seq (ptr-write-u8 out (* i 4) (logand v 255))
           (ptr-write-u8 out (vw-fixnum i) (logand (sar v 8) 255))
           (ptr-write-u8 out (+ (* i 4) 2) (logand (sar v 16) 255))
           (ptr-write-u8 out (+ (* i 4) 3) (logand (sar v 24) 255))))
    ;; A pattern of plain ASCII literals (`nlre--nat-literal-program').
    (defun nl_rxc_plain (x)
      (let* ((n (nl_rxc_g x 8)) (i 0) (ok (if (> n 0) (<= n 10910) 0)))
        (seq (while (if (= ok 1) (< i n) 0)
               (let* ((c (nl_rxc_b x i)))
                 (seq (if (if (>= c 128) 1 (if (= c 92) 1 (if (= c 91) 1 (if (= c 93) 1
                            (if (= c 42) 1 (if (= c 43) 1 (if (= c 63) 1 (if (= c 46) 1
                              (if (= c 94) 1 (= c 36))))))))))
                          (setq ok 0) 0)
                      (setq i (+ i 1)))))
             ok)))
    (defun nl_rxc_literal (x)
      (let* ((out (+ x (nl_rxc_g x 80))) (n (nl_rxc_g x 8))
             (fold (logand (nl_rxc_g x 48) 2)) (w 0) (i 0) (at 37)
             (m (if (< n 3) n 3)) (probe 0))
        (seq
         (while (< w 37) (seq (nl_rxc_word out w 0) (setq w (+ w 1))))
         (while (< i n)
           (let* ((c (nl_rxc_b x i)))
             (seq
              (if (if (/= fold 0) (nl_rxc_alpha c) 0)
                  (let* ((l (logior c 32)))
                    (seq (nl_rxc_word out at 2) (nl_rxc_word out (+ at 1) l)
                         (nl_rxc_word out (+ at 2) (- l 32))
                         (if (= i 0)
                             (seq (ptr-write-u8 out (+ 20 l) 1)
                                  (ptr-write-u8 out (+ 20 (- l 32)) 1))
                           0)
                         (if (< i m) (setq probe (+ (* probe 256) l)) 0)
                         (setq at (+ at 3))))
                (seq (nl_rxc_word out at 1) (nl_rxc_word out (+ at 1) c)
                     (if (= i 0) (ptr-write-u8 out (+ 20 c) 1) 0)
                     (if (< i m) (setq probe (+ (* probe 256) c)) 0)
                     (setq at (+ at 2))))
              (setq i (+ i 1)))))
         (nl_rxc_word out at 0)
         (nl_rxc_word out 0 2)
         (nl_rxc_word out 1 1)
         (nl_rxc_word out 2 (+ 1024 (if (/= fold 0) 6 2)))
         (nl_rxc_word out 3 37)
         (if (> n 1) (nl_rxc_word out 4 (+ probe (* m 16777216))) 0)
         (* 4 (+ at 1)))))
    ;; Arena layout for a pattern of LEN bytes.
    ;; `nlre--expand-search-spaces' on bytes: every maximal run of spaces
    ;; outside [...] and \\{...\\}, not followed by a repeat operator, becomes
    ;; the SLEN bytes at SP.  Answer the length; OUT 0 only measures.
    (defun nl_rxc_put (out o src i n)
      (let* ((k 0))
        (seq (if (= out 0) 0
               (while (< k n)
                 (seq (ptr-write-u8 out (+ o k) (ptr-read-u8 src (+ i k)))
                      (setq k (+ k 1)))))
             (+ o n))))
    (defun nl_rxc_spaces_repeat (src len i)
      (if (>= i len) 0
        (let* ((c (ptr-read-u8 src i)))
          (if (or (= c 42) (= c 43) (= c 63)) 1
            (if (if (= c 92) (< (+ i 1) len) 0) (= (ptr-read-u8 src (+ i 1)) 123) 0)))))
    ;; The SLEN unibyte bytes at SP as multibyte text (upper bytes become
    ;; raw-byte characters); answer the length, OUT 0 only measures.
    (defun nl_rxc_recode (sp slen out)
      (let* ((i 0) (o 0))
        (seq (while (< i slen)
               (let* ((c (ptr-read-u8 sp i)))
                 (seq (if (< c 128)
                          (seq (if (= out 0) 0 (ptr-write-u8 out o c)) (setq o (+ o 1)))
                        (seq (if (= out 0) 0
                               (seq (ptr-write-u8 out o (+ 192 (logand (sar c 6) 1)))
                                    (ptr-write-u8 out (+ o 1) (+ 128 (logand c 63)))))
                             (setq o (+ o 2))))
                      (setq i (+ i 1)))))
             o)))
    (defun nl_rxc_spaces (src len sp slen out)
      (let* ((i 0) (o 0) (inclass 0) (inrep 0))
        (seq
         (while (< i len)
           (let* ((c (ptr-read-u8 src i)))
             (cond
              ((if (= c 92) (< (+ i 1) len) 0)
               (let* ((next (ptr-read-u8 src (+ i 1))))
                 (seq (setq o (nl_rxc_put out o src i 2))
                      (if (if (= inclass 0) (= next 123) 0) (setq inrep 1)
                        (if (if (= inrep 1) (= next 125) 0) (setq inrep 0) 0))
                      (setq i (+ i 2)))))
              ((if (= inrep 0) (= c 91) 0)
               (seq (setq inclass 1) (setq o (nl_rxc_put out o src i 1)) (setq i (+ i 1))))
              ((if (= inclass 1) (= c 93) 0)
               (seq (setq inclass 0) (setq o (nl_rxc_put out o src i 1)) (setq i (+ i 1))))
              ((if (= inclass 0) (if (= inrep 0) (= c 32) 0) 0)
               (let* ((begin i))
                 (seq
                  (while (if (< i len) (= (ptr-read-u8 src i) 32) 0) (setq i (+ i 1)))
                  (if (= (nl_rxc_spaces_repeat src len i) 1)
                      (setq o (nl_rxc_put out o src begin (- i begin)))
                    (setq o (nl_rxc_put out o sp 0 slen))))))
              (t (seq (setq o (nl_rxc_put out o src i 1)) (setq i (+ i 1)))))))
         o)))
    (defun nl_rxc_arena_bytes (len)
      (+ 4096 (+ (* (+ (* len 6) 16) 32)
                 (+ (* (+ (sar len 1) 1) 256)
                    (+ (+ 1048576 524288) (+ (* len 80) 4979616))))))
    (defun nl_rxc_compile (src len flags x)
      (let* ((i 0)
             (nodes 4096)
             (maps (+ nodes (* (+ (* len 6) 16) 32)))
             (code (+ maps (* (+ (sar len 1) 1) 256)))
             (out (+ code 1048576)))
        (seq
         (while (< i 512) (seq (ptr-write-u64 x (* i 8) 0) (setq i (+ i 1))))
         (nl_rxc_p x 0 src) (nl_rxc_p x 8 len) (nl_rxc_p x 48 flags)
         (nl_rxc_p x 56 37) (nl_rxc_p x 88 nodes) (nl_rxc_p x 104 maps)
         (nl_rxc_p x 96 code) (nl_rxc_p x 80 out)
         (nl_rxc_p x 200 (+ out 524288))
         ;; Group children at 256, open flags 2048 bytes further.
         (nl_rxc_p x 160 256)
         ;; The empty expression has no first character, so the literal
         ;; form cannot describe it; the general form matches everywhere.
         (if (if (if (= len 0) 1 (nl_rxc_custom x)) 0 (= (nl_rxc_plain x) 1))
             (nl_rxc_literal x)
           (nl_rxc_finish x (nl_rxc_parse_alt x))))))
    (defun nl_rxc_finish (x root)
      (seq
       (if (if (= (nl_rxc_g x 40) 0) (< (nl_rxc_g x 16) (nl_rxc_g x 8)) 0)
           (nl_rxc_fail x 3) 0)
       (nl_rxc_p x 120 (+ 1 (if (< (nl_rxc_g x 24) 255) (nl_rxc_g x 24) 255)))
       (if (/= (nl_rxc_g x 40) 0) (- 0 (nl_rxc_g x 40))
         (if (/= (nl_rxc_g x 72) 0) -100
           (seq
            (nl_rxc_gen x root)
            (nl_rxc_emit x 0)
            (if (/= (nl_rxc_g x 40) 0) (- 0 (nl_rxc_g x 40))
              (if (/= (nl_rxc_g x 72) 0) -100 (nl_rxc_serialize x root))))))))
    (defun nl_rxc_cat_first (x top)
      (if (= top 0) 0
        (if (= (nl_rxc_f x top 0) 27) 1
          (if (= (nl_rxc_f x top 0) 21)
              (= (nl_rxc_f x (nl_rxc_f x top 8) 0) 27)
            0))))
    ;; `nlre--category-suffix-plan' with one capture register: a category
    ;; escape, an optional +, then only characters without case partners.
    (defun nl_rxc_suffix (x)
      (let* ((n (nl_rxc_g x 8)) (i (if (= (nl_rxc_b x 3) 43) 4 3))
             (begin i) (ok 1) (chars (if (= (nl_rxc_b x 3) 43) 4 3)))
        (if (if (/= (nl_rxc_g x 120) 1) 1
              (if (= (logand (nl_rxc_g x 48) 1) 0) 1
                (if (/= (nl_rxc_b x 0) 92) 1
                  (if (= (nl_rxc_b x 1) 99) 0 (/= (nl_rxc_b x 1) 67)))))
            0
          (seq
           (while (if (= ok 1) (< i n) 0)
             (let* ((dec (nl_rxc_dec x i)))
               (if (= (nl_rxc_caseless (sar dec 3)) 1)
                   (seq (setq i (+ i (logand dec 7))) (setq chars (+ chars 1)))
                 (setq ok 0))))
           (if (= ok 1) (if (> i begin) (> chars 4) 0) 0)))))
    (defun nl_rxc_caseless (c)
      (if (if (>= c 12353) (if (<= c 12543)
                                (if (= c 12539) 0 (if (< c 12441) 1 (> c 12444))) 0) 0)
          1
        (if (if (>= c 13312) (<= c 19903) 0) 1
          (if (if (>= c 19968) (<= c 40959) 0) 1
            (if (if (>= c 44032) (<= c 55203) 0) 1
              (if (>= c 131072) (<= c 195103) 0))))))
    (defun nl_rxc_serialize (x root)
      (let* ((out (+ x (nl_rxc_g x 80))) (fm (+ out 20)) (pc (nl_rxc_g x 56))
             (fold (logand (nl_rxc_g x 48) 2))
             (top (if (= (nl_rxc_f x root 0) 17) (nl_rxc_f x root 8) root))
             (flags (if (= fold 0) 0 ,nelisp-rx-fold-flag)) (w 0) (j 37))
        (seq
         (while (< w 37) (seq (nl_rxc_word out w 0) (setq w (+ w 1))))
         (if (if (= pc 40) (if (= (nl_rxc_code x 37) 27) (= (nl_rxc_code x 38) 0) 0) 0)
             (setq flags (logior flags ,nelisp-rx-high-class-flag)) 0)
         (if (if (nl_rxc_custom x) 0 (= (nl_rxc_first x root fm) 0))
             (seq (setq flags (logior flags ,nelisp-rx-first-map-flag))
                  (if (if (/= (nl_rxc_g x 144) 0) (nl_rxc_proof x root) 0)
                      (setq flags (logior flags ,nelisp-rx-starter-proof-flag)) 0))
           0)
         (if (if (/= (logand flags 2) 0) (nl_rxc_bol_start x top) 0)
             (setq flags (logior flags ,nelisp-rx-bol-start-flag)) 0)
         (if (/= (nl_rxc_g x 136) 0)
             (seq
              (if (/= (nl_rxc_g x 184) 0) (setq flags (logior flags ,nelisp-rx-category-union-flag)) 0)
              (setq flags (logior flags ,nelisp-rx-category-flag))
              (if (nl_rxc_cat_first x top) (setq flags (logior flags ,nelisp-rx-category-first-flag)) 0)
              (if (if (nl_rxc_custom x) 0 (= (nl_rxc_suffix x) 1)) (setq flags (logior flags ,nelisp-rx-category-suffix-flag)) 0))
           0)
         (if (nl_rxc_custom x) (setq flags (logior flags ,nelisp-rx-canonical-flag)) 0)
         (if (/= (nl_rxc_g x 224) 0) (setq flags (logior flags ,nelisp-rx-case-class-flag)) 0)
         (if (/= (nl_rxc_g x 176) 0) (setq flags (logior flags ,nelisp-rx-wide-literal-flag)) 0)
         (if (/= (nl_rxc_g x 168) 0) (setq flags (logior flags ,nelisp-rx-posix-syntax-flag)) 0)
         (if (/= (nl_rxc_g x 144) 0) (setq flags (logior flags ,nelisp-rx-syntax-assert-flag)) 0)
         (if (/= (nl_rxc_g x 152) 0) (setq flags (logior flags ,nelisp-rx-syntax-class-flag)) 0)
         (if (if (= (nl_rxc_g x 144) 0) (= (nl_rxc_g x 192) 0) 0)
             (setq flags (logior flags ,nelisp-rx-property-free-flag)) 0)
         (if (if (= top 0) 0 (= (nl_rxc_f x top 0) 13))
             (setq flags (logior flags ,nelisp-rx-anchored-flag)) 0)
         ;; Tag 20 is the lazy star, tag 2 the any-but-newline atom.
         (if (if (= top 0) 0
               (if (= (nl_rxc_f x top 0) 20)
                   (= (nl_rxc_f x (nl_rxc_f x top 8) 0) 2) 0))
             (setq flags (logior flags ,nelisp-rx-line-start-flag)) 0)
         (nl_rxc_word out 0 (+ (* 2 (nl_rxc_g x 120)) (nl_rxc_g x 64)))
         (nl_rxc_word out 1 (nl_rxc_g x 120))
         (nl_rxc_word out 2 flags)
         (nl_rxc_word out 3 37)
         (nl_rxc_word out 4 (if (nl_rxc_custom x) 0 (nl_rxc_probe x top)))
         (while (< j pc) (seq (nl_rxc_word out j (nl_rxc_code x j)) (setq j (+ j 1))))
         (if (/= (nl_rxc_g x 72) 0) -100 (* 4 pc))))))
  "Native regexp compiler unit.")

(provide 'nelisp-cc-regexp-compile)
;;; nelisp-cc-regexp-compile.el ends here
