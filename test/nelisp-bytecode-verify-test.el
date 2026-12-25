;;; nelisp-bytecode-verify-test.el --- byte-code checker tests (bcverify1) -*- lexical-binding: t; -*-
;; Run on a binary built with NELISP_BCVERIFY=1 (it provides `nelisp--byte-code-verify'):
;;   ulimit -v 8388608; ./target/nelisp --cold-load-from build/nemacs-runtime.dump --eval '(progn (nemacs-runtime-dump-reinit) (load "test/nelisp-bytecode-verify-test.el" nil t t))'
;; The native checker answers 0 or REASON + 256 * PC.  `nelisp-bcv-ref' below is an independent
;; slow checker in plain Lisp (fixpoint sweeps, explicit per-opcode names from GNU 31.1 bytecomp.el)
;; with the same reason numbers.  It also runs on GNU Emacs: (nelisp-bcv-ref-selftest).

(defconst nelisp-bcv-ref-net
  [1 nil nil nil nil nil nil nil 1 nil nil nil nil nil nil nil -1 nil nil nil nil nil nil nil -1 nil nil nil nil nil nil nil 0 nil nil nil nil nil nil nil 0 nil nil nil nil nil nil nil 0 -1 -1 nil nil nil nil nil -1 0 0 0 0 -1 -1 0 0 0 -1 0 -1 -2 -3 0 -1 -2 0 0 -1 -1 -1 -2 -1 -2 -3 0 0 -1 -1 -1 -1 -1 -1 0 -1 -1 -1 -1 1 0 0 0 1 1 0 1 1 1 0 0 1 1 1 1 1 0 0 0 1 0 0 -1 -1 0 0 -1 -1 -1 1 0 nil 1 0 -1 -1 -1 -1 -1 -1 1 0 0 0 -1 -1 -2 0 -1 nil -2 0 0 0 0 -1 -1 -1 -1 -1 -1 -1 0 -1 -1 0 0 -1 -1 -1 0 0 nil nil nil nil nil nil nil nil nil -1 -1 nil nil nil -2 nil nil nil nil nil nil nil nil 1 nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil ]
  "byte-stack+-info of GNU 31.1 bytecomp.el, copied: net depth change, nil = takes OPERAND values and pushes one.")
(defconst nelisp-bcv-ref-names
  [byte-stack-ref nil nil nil nil nil nil nil byte-varref nil nil nil nil nil nil nil byte-varset nil nil nil nil nil nil nil byte-varbind nil nil nil nil nil nil nil byte-call nil nil nil nil nil nil nil byte-unbind nil nil nil nil nil nil nil byte-pophandler byte-pushconditioncase byte-pushcatch nil nil nil nil nil byte-nth byte-symbolp byte-consp byte-stringp byte-listp byte-eq byte-memq byte-not byte-car byte-cdr byte-cons byte-list1 byte-list2 byte-list3 byte-list4 byte-length byte-aref byte-aset byte-symbol-value byte-symbol-function byte-set byte-fset byte-get byte-substring byte-concat2 byte-concat3 byte-concat4 byte-sub1 byte-add1 byte-eqlsign byte-gtr byte-lss byte-leq byte-geq byte-diff byte-negate byte-plus byte-max byte-min byte-mult byte-point byte-save-current-buffer-OBSOLETE byte-goto-char byte-insert byte-point-max byte-point-min byte-char-after byte-following-char byte-preceding-char byte-current-column byte-indent-to byte-scan-buffer-OBSOLETE byte-eolp byte-eobp byte-bolp byte-bobp byte-current-buffer byte-set-buffer byte-save-current-buffer byte-set-mark-OBSOLETE byte-interactive-p-OBSOLETE byte-forward-char byte-forward-word byte-skip-chars-forward byte-skip-chars-backward byte-forward-line byte-char-syntax byte-buffer-substring byte-delete-region byte-narrow-to-region byte-widen byte-end-of-line nil byte-constant2 byte-goto byte-goto-if-nil byte-goto-if-not-nil byte-goto-if-nil-else-pop byte-goto-if-not-nil-else-pop byte-return byte-discard byte-dup byte-save-excursion byte-save-window-excursion-OBSOLETE byte-save-restriction byte-catch-OBSOLETE byte-unwind-protect byte-condition-case-OBSOLETE byte-temp-output-buffer-setup-OBSOLETE byte-temp-output-buffer-show-OBSOLETE nil byte-set-marker byte-match-beginning byte-match-end byte-upcase byte-downcase byte-string= byte-string< byte-equal byte-nthcdr byte-elt byte-member byte-assq byte-nreverse byte-setcar byte-setcdr byte-car-safe byte-cdr-safe byte-nconc byte-quo byte-rem byte-numberp byte-integerp nil nil nil nil nil nil byte-listN byte-concatN byte-insertN byte-stack-set byte-stack-set2 nil nil byte-discardN byte-switch nil nil nil nil nil nil nil nil byte-constant nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil ])

(defconst nelisp-bcv-reasons
  '((1 . not-bytecode) (2 . template-not-fixnum) (3 . template-invalid) (4 . stack-size-invalid)
    (5 . code-not-string) (6 . empty-code) (7 . constants-not-vector) (8 . invalid-opcode)
    (9 . operand-outside-string) (10 . constant-index) (11 . jump-outside) (12 . jump-not-start)
    (13 . initial-depth) (14 . underflow) (15 . overflow) (16 . depth-mismatch) (17 . falls-off-end)
    (18 . switch-no-constant) (19 . switch-table-unreadable) (21 . switch-entered-by-jump)
    (22 . switch-budget) (23 . scratch-unavailable)))

(defun nelisp-bcv-ref--base (op)
  (cond ((< op 8) 0) ((< op 48) (* 8 (/ op 8))) ((>= op 192) 192) (t op)))

(defun nelisp-bcv-ref--len (op)
  "Instruction length, 0 for an opcode GNU bytecode.c does not define."
  (let ((name (aref nelisp-bcv-ref-names (nelisp-bcv-ref--base op))))
    (cond ((null name) 0)
          ((= op 0) 0)
          ;; bytecomp.el names 107 and 115 (obsolete), but bytecode.c has no case for them.
          ((memq op '(107 115)) 0)
          ((< op 48) (let ((m (% op 8))) (cond ((< m 6) 1) ((= m 6) 2) (t 3))))
          ((memq name '(byte-pushconditioncase byte-pushcatch byte-constant2 byte-goto
                        byte-goto-if-nil byte-goto-if-not-nil byte-goto-if-nil-else-pop
                        byte-goto-if-not-nil-else-pop byte-stack-set2)) 3)
          ((memq name '(byte-listN byte-concatN byte-insertN byte-stack-set byte-discardN)) 2)
          (t 1))))

(defun nelisp-bcv-ref--operand (bytes pc op)
  (let ((name (aref nelisp-bcv-ref-names (nelisp-bcv-ref--base op))) (len (nelisp-bcv-ref--len op)))
    (cond ((< op 8) (if (< op 6) op (if (= op 6) (aref bytes (1+ pc)) (+ (aref bytes (1+ pc)) (* 256 (aref bytes (+ pc 2)))))))
          ((< op 48) (let ((m (% op 8))) (cond ((< m 6) m) ((= m 6) (aref bytes (1+ pc)))
                                              (t (+ (aref bytes (1+ pc)) (* 256 (aref bytes (+ pc 2))))))))
          ((= len 3) (+ (aref bytes (1+ pc)) (* 256 (aref bytes (+ pc 2)))))
          ((= len 2) (aref bytes (1+ pc)))
          (t (ignore name) 0))))

(defun nelisp-bcv-ref--need-net (op arg)
  "Return (NEED . NET) of the fall-through of OP with operand ARG."
  (let* ((base (nelisp-bcv-ref--base op)) (name (aref nelisp-bcv-ref-names base))
         (net0 (aref nelisp-bcv-ref-net base)))
    (cond ((= base 0) (cons (1+ arg) 1))
          ((= base 32) (cons (1+ arg) (- arg)))
          ((memq name '(byte-stack-set byte-stack-set2)) (cons (1+ arg) -1))
          ((eq name 'byte-discardN)
           (cons (if (/= 0 (logand arg 128)) (1+ (logand arg 127)) arg) (- (logand arg 127))))
          ((memq name '(byte-listN byte-concatN byte-insertN)) (cons arg (- 1 arg)))
          ((eq name 'byte-switch) (cons 2 -2))
          ((memq name '(byte-varset byte-varbind byte-goto-if-nil byte-goto-if-not-nil
                        byte-goto-if-nil-else-pop byte-goto-if-not-nil-else-pop byte-return
                        byte-discard byte-unwind-protect byte-pushcatch byte-pushconditioncase
                        byte-dup))
           (cons 1 net0))
          ((memq name '(byte-pophandler byte-unbind byte-save-current-buffer-OBSOLETE
                        byte-save-current-buffer byte-save-excursion byte-save-restriction byte-goto))
           (cons 0 0))
          ((> net0 0) (cons 0 net0))
          ((= net0 0) (cons 1 0))
          (t (cons (- 1 net0) net0)))))

(defun nelisp-bcv-ref (fn)
  "Slow reference checker.  Return 0 or REASON + 256 * PC."
  (let ((tpl (aref fn 0)) (code (aref fn 1)) (consts (aref fn 2)) (maxd (aref fn 3)))
    (catch 'done
      (unless (integerp tpl) (throw 'done 2))
      (when (or (< tpl 0) (> (ash tpl -8) 127)) (throw 'done 3))
      (unless (and (integerp maxd) (<= 0 maxd 131063)) (throw 'done 4))
      (let ((init (+ (ash tpl -8) (if (/= 0 (logand tpl 128)) 1 0))))
        (when (> init maxd) (throw 'done 13))
        (unless (stringp code) (throw 'done 5))
        (unless (vectorp consts) (throw 'done 7))
        (let* ((bytes (string-to-list code)) (bytes (vconcat bytes)) (len (length bytes))
               (nconst (length consts)) (starts (make-vector (1+ len) nil)) (ops nil) (pc 0))
          (when (= len 0) (throw 'done 6))
          ;; pass 1
          (while (< pc len)
            (let* ((op (aref bytes pc)) (l (nelisp-bcv-ref--len op)))
              (when (= l 0) (throw 'done (+ 8 (* 256 pc))))
              (when (> (+ pc l) len) (throw 'done (+ 9 (* 256 pc))))
              (aset starts pc t)
              (let ((arg (nelisp-bcv-ref--operand bytes pc op)))
                (when (or (and (>= op 8) (< op 32) (>= arg nconst))
                          (and (= op 129) (>= arg nconst))
                          (and (>= op 192) (>= (- op 192) nconst)))
                  (throw 'done (+ 10 (* 256 pc)))))
              (push (list pc op l) ops)
              (setq pc (+ pc l))))
          (setq ops (nreverse ops))
          ;; pass 2: targets and switch tables
          (let ((prev nil) (targets (make-vector (1+ len) nil)) (budget (+ 256 (* 16 len))))
            (dolist (ins ops)
              (let* ((pc (nth 0 ins)) (op (nth 1 ins)) (arg (nelisp-bcv-ref--operand bytes pc op))
                     (name (aref nelisp-bcv-ref-names (nelisp-bcv-ref--base op))))
                (cond ((memq name '(byte-goto byte-goto-if-nil byte-goto-if-not-nil
                                    byte-goto-if-nil-else-pop byte-goto-if-not-nil-else-pop
                                    byte-pushcatch byte-pushconditioncase))
                       (when (>= arg len) (throw 'done (+ 11 (* 256 pc))))
                       (unless (aref starts arg) (throw 'done (+ 12 (* 256 pc))))
                       (aset targets arg t))
                      ((eq name 'byte-switch)
                       (let* ((k (and prev (let ((pop (nth 1 prev)))
                                             (cond ((>= pop 192) (- pop 192))
                                                   ((= pop 129) (nelisp-bcv-ref--operand bytes (nth 0 prev) pop))))))
                              (table (and k (aref consts k))))
                         (unless k (throw 'done (+ 18 (* 256 pc))))
                         (unless (hash-table-p table) (throw 'done (+ 19 (* 256 pc))))
                         ))))
              (setq prev ins))
            ;; pass 3: fixpoint of depths
            (let ((depth (make-vector (1+ len) nil)) (switch-seen (make-vector (1+ len) nil)) (changed t) (reach (make-vector (1+ len) nil))
                  (tab-of (lambda (pc) (let ((p nil)) (dolist (i ops) (when (< (nth 0 i) pc) (setq p i)))
                                         (let ((pop (nth 1 p))) (aref consts (if (>= pop 192) (- pop 192)
                                                                             (nelisp-bcv-ref--operand bytes (nth 0 p) pop))))))))
              (aset depth 0 init)
              (while changed
                (setq changed nil)
                (dolist (ins ops)
                  (let* ((pc (nth 0 ins)) (op (nth 1 ins)) (l (nth 2 ins)) (d (aref depth pc)))
                    (when d
                      (let* ((arg (nelisp-bcv-ref--operand bytes pc op))
                             (name (aref nelisp-bcv-ref-names (nelisp-bcv-ref--base op)))
                             (nn (nelisp-bcv-ref--need-net op arg)) (nd (+ d (cdr nn)))
                             (edges nil))
                        (aset reach pc t)
                        (when (< d (car nn)) (throw 'done (+ 14 (* 256 pc))))
                        (when (< nd 0) (throw 'done (+ 14 (* 256 pc))))
                        (when (> nd maxd) (throw 'done (+ 15 (* 256 pc))))
                        (when (and (eq name 'byte-switch) (aref targets pc)) (throw 'done (+ 21 (* 256 pc))))
                        (unless (memq name '(byte-goto byte-return))
                          (when (>= (+ pc l) len) (throw 'done (+ 17 (* 256 pc))))
                          (push (cons (+ pc l) nd) edges))
                        (cond ((memq name '(byte-goto byte-goto-if-nil byte-goto-if-not-nil))
                               (push (cons arg nd) edges))
                              ((memq name '(byte-goto-if-nil-else-pop byte-goto-if-not-nil-else-pop
                                            byte-pushcatch byte-pushconditioncase))
                               (push (cons arg d) edges))
                              ((eq name 'byte-switch)
                               ;; Table values are checked for reachable switches only, once each.
                               (maphash (lambda (_k v)
                                          (unless (aref switch-seen pc) (setq budget (1- budget)))
                                          (when (< budget 0) (throw 'done (+ 22 (* 256 pc))))
                                          (when (integerp v)
                                            (when (or (< v 0) (>= v len)) (throw 'done (+ 11 (* 256 pc))))
                                            (unless (aref starts v) (throw 'done (+ 12 (* 256 pc))))
                                            (when (= 183 (aref bytes v)) (throw 'done (+ 21 (* 256 pc))))
                                            (push (cons v nd) edges)))
                                        (funcall tab-of pc))
                               (aset switch-seen pc t)))
                        (dolist (e edges)
                          (let ((old (aref depth (car e))))
                            (cond ((null old) (aset depth (car e) (cdr e)) (setq changed t))
                                  ((/= old (cdr e)) (throw 'done (+ 16 (* 256 (car e))))))))))))))
            0))))))

(defun nelisp-bcv-ref-selftest ()
  "On GNU Emacs: every lexical byte-code function of the running image must pass."
  (let ((n 0) (bad nil))
    (mapatoms (lambda (s) (let ((f (and (fboundp s) (symbol-function s))))
                            (when (and (byte-code-function-p f) (integerp (aref f 0)))
                              (setq n (1+ n))
                              (let ((r (nelisp-bcv-ref f))) (unless (eq r 0) (push (list s r) bad)))))))
    (list n (length bad) (seq-take bad 10))))

;;; Native checker, negative tests and mutation test (NELISP_BCVERIFY=1 binary only).

(defun nelisp-bcv-test--mk (tpl bytes consts depth)
  (make-byte-code tpl (apply #'unibyte-string bytes) consts depth))

(defconst nelisp-bcv-test--negatives
  ;; (NAME EXPECTED-REASON TEMPLATE BYTES CONSTANTS DEPTH): each breaks exactly one condition.
  `((template-not-fixnum 2 nil (192 135) [1] 1)
    (template-invalid 3 -1 (192 135) [1] 1)
    (template-max-args 3 ,(* 256 128) (192 135) [1] 1)
    (stack-size-too-big 4 0 (192 135) [1] 200000)
    (initial-depth 13 513 (135) [] 1)
    (empty-code 6 0 () [] 1)
    (invalid-opcode-0 8 0 (0 135) [] 1)
    (invalid-opcode-51 8 0 (51 135) [] 1)
    (invalid-opcode-184 8 0 (192 184 135) [1] 1)
    (operand-outside 9 0 (192 130 3) [1] 1)
    (operand-outside-varref6 9 0 (14) [] 1)
    (constant-index-const 10 0 (193 135) [1] 1)
    (constant-index-varref 10 0 (8 135) [] 1)
    (constant-index-constant2 10 0 (129 1 0 135) [1] 1)
    (jump-outside 11 0 (192 130 9 0) [1] 1)
    (jump-not-start 12 0 (192 130 2 0 135) [1] 1)
    (handler-jump-not-start 12 0 (192 49 2 0 135) [1] 1)
    (underflow 14 0 (136 192 135) [1] 1)
    (underflow-call 14 0 (192 33 135) [1] 2)
    (overflow 15 0 (192 192 135) [1] 1)
    (depth-mismatch 16 0 (192 134 6 0 192 192 135) [1] 2)
    (handler-depth-mismatch 16 0 (192 50 6 0 192 192 135) [1] 2)
    (falls-off-end 17 0 (192) [1] 1)
    (switch-no-constant 18 0 (192 137 183 135) [1] 2)
    (switch-not-hash 19 0 (192 193 183 135) [1 2] 2)
    (stack-ref-too-deep 14 0 (192 3 135) [1] 2)
    (discardN-too-many 14 0 (192 182 2 135) [1] 2)
    (discardN-preserve-too-many 14 0 (192 182 130 135) [1] 2)))

(defun nelisp-bcv-test--switch-fixture (target)
  "A switch whose table maps key a to TARGET and b to 3.  Code: const key, const table, switch,
const+return at 3, goto 3 at 5 (a valid target is 3 or 5; 6 is an operand byte)."
  (let ((h (make-hash-table :test 'eq)))
    (puthash 'a target h) (puthash 'b 3 h)
    (nelisp-bcv-test--mk 0 '(192 193 183 192 135 130 3 0) (vector 'a h) 2)))

(defun nelisp-bcv-test-run ()
  (let ((fails 0) (reason-of (lambda (r) (if (eq r 0) 0 (logand r 255)))))
    (cl-flet ((check (name got want)
                (unless (equal got want) (setq fails (1+ fails))
                        (princ (format "FAIL %s: got %S want %S\n" name got want)))))
      ;; positive controls
      (check 'ok-const-return (nelisp--byte-code-verify (nelisp-bcv-test--mk 0 '(192 135) [1] 1)) 0)
      (check 'ok-handler (nelisp--byte-code-verify
                          (nelisp-bcv-test--mk 0 '(192 50 6 0 192 135 135) [1] 2)) 0)
      (check 'ok-switch (nelisp--byte-code-verify (nelisp-bcv-test--switch-fixture 5)) 0)
      (check 'ref-ok-switch (nelisp-bcv-ref (nelisp-bcv-test--switch-fixture 5)) 0)
      ;; negatives, native and reference
      (dolist (n nelisp-bcv-test--negatives)
        (let* ((obj (nelisp-bcv-test--mk (nth 2 n) (nth 3 n) (nth 4 n) (nth 5 n)))
               (nat (nelisp--byte-code-verify obj)) (ref (nelisp-bcv-ref obj)))
          (check (list (nth 0 n) 'native) (funcall reason-of nat) (nth 1 n))
          (check (list (nth 0 n) 'ref) (funcall reason-of ref) (nth 1 n))))
      ;; switch: a table value that is not an instruction start / outside, and a jump onto the switch
      (check 'switch-target-not-start (funcall reason-of (nelisp--byte-code-verify (nelisp-bcv-test--switch-fixture 6))) 12)
      (check 'switch-target-outside (funcall reason-of (nelisp--byte-code-verify (nelisp-bcv-test--switch-fixture 99))) 11)
      (check 'switch-entered-by-jump
             (funcall reason-of (nelisp--byte-code-verify
                                 (let ((h (make-hash-table :test 'eq)))
                                   (puthash 'a 7 h) (puthash 'b 7 h)
                                   (nelisp-bcv-test--mk 0 '(192 193 130 6 0 193 183 192 135) (vector 'a h) 2))))
             21)
      ;; handler depth: pushcatch at depth 1 leaves 0 on the fall-through path and 1 at the target;
      ;; a target that expects another depth is a mismatch
      (check 'handler-target-depth
             (funcall reason-of (nelisp--byte-code-verify
                                 (nelisp-bcv-test--mk 0 '(192 50 6 0 192 192 135) [1] 2)))
             16))
    (princ (format "negative/positive fixtures: %d failures\n" fails))
    fails))

(defun nelisp-bcv-test--collect ()
  "All byte-code objects reachable from the symbols, sorted by name for a fixed order."
  (let ((seen (make-hash-table :test 'eq)) (out nil) (syms nil))
    (mapatoms (lambda (s) (when (and (fboundp s) (byte-code-function-p (symbol-function s))) (push s syms))))
    (setq syms (sort syms (lambda (a b) (string< (symbol-name a) (symbol-name b)))))
    (dolist (s syms)
      (let ((f (symbol-function s)))
        (unless (gethash f seen) (puthash f t seen) (push (cons s f) out))))
    (nreverse out)))

(defun nelisp-bcv-test-mutate (&optional count)
  "Mutate one random byte of COUNT (default 2000) real functions; compare native and reference."
  (let* ((fns (vconcat (nelisp-bcv-test--collect))) (n (length fns)) (state 12345)
         (disagree 0) (rejected 0) (cases 0) (reason-diff 0)
         (next (lambda (m) (setq state (% (+ (* state 1103515245) 12345) 2147483648)) (% (/ state 16) m))))
    (dotimes (_ (or count 2000))
      (let* ((f (cdr (aref fns (funcall next n)))) (code (aref f 1)))
        (when (and (integerp (aref f 0)) (> (length code) 0))
          (let* ((pos (funcall next (length code))) (val (funcall next 256))
                 (new (copy-sequence code)))
            (aset new pos val)
            (let* ((obj (make-byte-code (aref f 0) new (aref f 2) (aref f 3)))
                   (nat (nelisp--byte-code-verify obj)) (ref (nelisp-bcv-ref obj)))
              (setq cases (1+ cases))
              (unless (eq nat 0) (setq rejected (1+ rejected)))
              (unless (eq (eq nat 0) (eq ref 0))
                (setq disagree (1+ disagree))
                (princ (format "DISAGREE %S pos=%d val=%d native=%S ref=%S\n" (car (aref fns 0)) pos val nat ref)))
              (when (and (not (eq nat ref)) (eq (eq nat 0) (eq ref 0)))
                (setq reason-diff (1+ reason-diff))))))))
    (princ (format "mutation: cases=%d rejected=%d verdict-disagree=%d reason-or-pc-differs=%d\n"
                   cases rejected disagree reason-diff))
    disagree))
