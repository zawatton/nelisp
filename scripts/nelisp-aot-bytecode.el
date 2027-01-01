;;; nelisp-aot-bytecode.el --- build-time AOT of GNU bytecode  -*- lexical-binding: t; -*-

;;; Commentary:

;; Build-time AOT of GNU bytecode.  A translator turns selected GNU bytecode
;; functions (the exact objects the boot image bakes from vendor macroexp.el)
;; into build-DSL defuns `wf_aot_N' that the standalone build compiles to
;; machine code.  The VM call arm `wf_bytecode_w_function' and the VM generic
;; call arm enter them through an install table; the heap object layout and the
;; GC roots are unchanged (the operand stack lives in native locals, which the
;; collector scans conservatively on the main thread; worker threads always
;; run the VM).
;;
;; Runtime pieces:
;;  - `nelisp--aot-table' (Lisp vector, GC-rooted): slots 0..K-1 hold the
;;    installed bytecode objects, slots K..2K-1 are fixnum entry counters
;;    (observable by the regression smoke), then `nelisp--aot-lean-words' words
;;    of lean-call counters and a seal slot (`t' once every row is installed).
;;  - `nelisp--aot-install' (boot Lisp) fills slot ID only when the live
;;    object's arity, code string and constants are `equal' to the build-time
;;    values; a mismatch leaves the function on the VM.
;;  - `nl_aot_state' (464 BSS bytes) caches the table: +0 mirror entry, +8
;;    its `nl_mxcache_epoch', +24 installed-table epoch+1,
;;    +208+8i installed object words (16 rows), +96 table data address, +336+8i
;;    constants data addresses, +176 lean counter region address, +184 the captured
;;    `autoload-do-load' object and +192 the symbol `autoload' (0 when not
;;    heap words), which guard the inline autoload-do-load fast path.
;;
;; Build-time switches (environment variables):
;;  - NELISP_AOT_LIST: comma separated override of the translated functions.
;;  - NELISP_AOT_PROF=1: per-site counters for the slow/generic operations
;;    (`wf_aot_prof'); the default build emits no profiling code at all.
;;  - NELISP_AOT_DEFER=1: the image keeps the table in `nelisp--aot-table-saved'
;;    and starts with `nelisp--aot-table' detached (everything runs on the VM).
;; The regression smoke is test/nelisp-aot-bytecode-standalone-smoke.sh.

;;; Code:

(require 'cl-lib)
(require 'nelisp-value-layout)

(declare-function nelisp-boot-image-provider "nelisp-boot-image" (feature))

(defconst nelisp-aot-bytecode-build-list
  (let ((env (getenv "NELISP_AOT_LIST")))
    (if env
        (mapcar #'intern (split-string env "," t))
      '(macroexp--cons macroexp--all-forms macroexpand-1 macroexp--all-clauses
        macroexp-macroexpand macroexp--expand-all function-get
        backquote-process backquote-listify byte-run--parse-body defun
        macroexp--compiler-macro pcase--expand pcase--u gv-get)))
  "Functions the build tries to translate, in id order.
Names in `nelisp-aot-bytecode-subr-names' come from the staged GNU subr.el, the
others from vendor macroexp.el.
NELISP_AOT_LIST (comma separated, possibly empty) overrides it for measurements.")

(defconst nelisp-aot-bytecode-subr-names
  '(function-get backquote-process backquote-listify byte-run--parse-body defun)
  "Build-list functions whose bytecode object comes from the staged subr.el
or the baked backquote provider (see
`nelisp-aot-bytecode-subr-source-function').
They are defined after the macroexp provider, so their install forms are emitted
late (`nelisp-aot-bytecode-late-install-source').")

(defconst nelisp-aot-bytecode-expander-names '(pcase--expand pcase--u gv-get)
  "Rows whose byte-code objects come from pcase and gv.")

(defconst nelisp-aot-bytecode-replay-only-names
  (cons 'macroexp--compiler-macro nelisp-aot-bytecode-expander-names)
  "Extra expander rows installed after the runtime language providers load.")

(defvar nelisp-aot-bytecode-subr-source-function nil
  "Function of one argument NAME returning the boot text that defines NAME in
staged subr.el, exactly as the standalone build compiles it, or nil.  The
standalone build sets it; when nil, the subr.el rows are not translated.")

(defvar nelisp-aot-bytecode--subr-texts nil)
(defun nelisp-aot-bytecode-subr-text (name)
  "Return the staged subr.el boot text defining NAME, or nil.
The text is the one the standalone build compiles."
  (let ((hit (assq name nelisp-aot-bytecode--subr-texts)))
    (if hit (cdr hit)
      (let ((text (and nelisp-aot-bytecode-subr-source-function
                       (funcall nelisp-aot-bytecode-subr-source-function name))))
        (push (cons name text) nelisp-aot-bytecode--subr-texts)
        text))))

(defun nelisp-aot-bytecode--late-name-p (name)
  (or (memq name nelisp-aot-bytecode-subr-names)
      (memq name nelisp-aot-bytecode-expander-names)))

(define-error 'nelisp-aot-refused "AOT translation refused")

(defvar nelisp-aot-bytecode--macroexp-text nil "Cache of the macroexp.el boot provider text.")

(defun nelisp-aot-bytecode-macroexp-text ()
  "Return the boot provider text of macroexp.el (computed once per process)."
  (or nelisp-aot-bytecode--macroexp-text
      (setq nelisp-aot-bytecode--macroexp-text
            (nelisp-boot-image-provider 'macroexp))))

(defun nelisp-aot-bytecode--make-form (text name)
  "Return the `make-byte-code' form NAME is defined by in TEXT, or nil.
A macro expander is installed as (fset NAME (cons macro (make-byte-code ...)))."
  (let ((pos (and (stringp text)
                  (or (string-match (format "(fset '%s (make-byte-code " (regexp-quote (symbol-name name)))
                                    text)
                      (string-match (format "(fset '%s (cons 'macro (make-byte-code " (regexp-quote (symbol-name name)))
                                    text)))))
    (when pos
      (let* ((form (car (read-from-string text pos)))
             (fn (nth 2 form)))
        (when (and (eq (car-safe fn) 'cons) (equal (nth 1 fn) ''macro))
          (setq fn (nth 2 fn)))
        (and (eq (car-safe form) 'fset)
             (eq (car-safe fn) 'make-byte-code)
             fn)))))

(defun nelisp-aot-bytecode--object (make-form)
  "Evaluate MAKE-FORM on the host and return the byte-code object."
  (eval make-form t))

;;;; Translator

(defun nelisp-aot--refuse (fmt &rest args)
  "Signal `nelisp-aot-refused' with the formatted reason.
The refused function stays on the VM."
  (signal 'nelisp-aot-refused (list (apply #'format fmt args))))

;; Opcode classes.
(defconst nelisp-aot--ops-1 '(1 2 3 4 5 8 9 10 11 12 13 16 17 18 19 20 21 24 25 26 27 28 29
                              32 33 34 35 36 37 40 41 42 43 44 45 48 56 57 58 59 60 61 62 64 65 66
                              67 68 69 70 71 75 78 83 84 85 86 87 88 89 135 136 137 154 158 159 162 163 164 166 183)
  "Supported single-byte opcodes (constants >= 192 are added in the decoder).")

(defun nelisp-aot--decode (code)
  "Decode CODE (a unibyte string) into a vector of (OP OPERAND LEN) by pc."
  (let* ((n (length code)) (v (make-vector n nil)) (pc 0))
    (while (< pc n)
      (let* ((op (aref code pc))
             (len (cond ((or (memq op nelisp-aot--ops-1) (>= op 192)) 1)
                        ((memq op '(6 14 22 30 46 175 178 182)) 2)
                        ((memq op '(7 15 23 31 47 49 129 130 131 132 133 134)) 3)
                        (t (nelisp-aot--refuse "unsupported opcode %d at %d" op pc)))))
        (when (> (+ pc len) n) (nelisp-aot--refuse "truncated instruction at %d" pc))
        (aset v pc (list op
                         (cond ((= len 1) nil)
                               ((= len 2) (aref code (1+ pc)))
                               (t (+ (aref code (1+ pc)) (* 256 (aref code (+ pc 2))))))
                         len))
        (setq pc (+ pc len))))
    v))

(defun nelisp-aot--var-index (op arg)
  "Constant index of a varref/varset/varbind/unbind-family opcode OP (operand ARG)."
  (let ((low (logand op 7))) (if (< low 6) low arg)))

(defun nelisp-aot--analyze (insns nargs depth consts)
  "Return (SPS LEADERS MAXSP CTXS SWITCHES): static stack depth by pc, sorted
block leaders, deepest stack, the condition-case region of each pc
\(nil or (HANDLER-PC . SAVED-SP)) and an alist pc -> switch target pcs."
  (let* ((nconst (length consts))
         (sps (make-vector (length insns) nil)) (ctxs (make-vector (length insns) nil))
         (bds (make-vector (length insns) nil)) (maxbd 0)
         (work (list (list 0 nargs nil 0)))
         (leaders (list 0)) (maxsp nargs) (switches nil))
    (while work
      (let* ((item (pop work)) (pc (nth 0 item)) (sp (nth 1 item)) (ctx (nth 2 item))
             (bd (nth 3 item)) (lastc nil))
        (catch 'done
          (while t
            (when (>= pc (length insns)) (nelisp-aot--refuse "falls off the end"))
            (let ((seen (aref sps pc)))
              (when seen
                (unless (and (= seen sp) (equal (aref ctxs pc) ctx) (= (aref bds pc) bd))
                  (nelisp-aot--refuse "inconsistent depth or handler at %d" pc))
                (throw 'done nil)))
            (aset sps pc sp) (aset ctxs pc ctx) (aset bds pc bd)
            (let* ((ins (or (aref insns pc) (nelisp-aot--refuse "pc %d is not an instruction start" pc)))
                   (op (car ins)) (arg (cadr ins)) (len (nth 2 ins))
                   (next (+ pc len)) (thisc nil))
              (cond
               ((<= 1 op 7)
                (let ((n (if (<= op 5) op arg)))
                  (when (< n 1) (nelisp-aot--refuse "stack-ref 0"))
                  (when (>= n sp) (nelisp-aot--refuse "stack-ref below frame"))
                  (setq sp (1+ sp))))
               ((<= 8 op 15)
                (when (>= (nelisp-aot--var-index op arg) nconst) (nelisp-aot--refuse "varref constant range"))
                (setq sp (1+ sp)))
               ((or (<= 16 op 23) (<= 24 op 31))
                (when (>= (nelisp-aot--var-index op arg) nconst) (nelisp-aot--refuse "var constant range"))
                (when (< sp 1) (nelisp-aot--refuse "varset underflow"))
                (when (and ctx (<= 24 op 31)) (nelisp-aot--refuse "varbind inside handler region"))
                (when (<= 24 op 31) (setq bd (1+ bd)) (setq maxbd (max maxbd bd)))
                (setq sp (1- sp)))
               ((<= 40 op 47)
                (when ctx (nelisp-aot--refuse "unbind inside handler region"))
                (let ((n (nelisp-aot--var-index op arg)))
                  (when (< bd n) (nelisp-aot--refuse "unbind below binding depth"))
                  (setq bd (- bd n))))
               ((= op 137) (when (< sp 1) (nelisp-aot--refuse "dup underflow")) (setq sp (1+ sp)))
               ((= op 136) (when (< sp 1) (nelisp-aot--refuse "discard underflow")) (setq sp (1- sp)))
               ((= op 182)
                (let ((n (logand arg 127)))
                  (when (< sp (+ n (if (/= (logand arg 128) 0) 1 0))) (nelisp-aot--refuse "discardN underflow"))
                  (setq sp (- sp n))))
               ((or (= op 129) (>= op 192))
                (let ((i (if (= op 129) arg (- op 192))))
                  (when (>= i nconst) (nelisp-aot--refuse "constant index out of range"))
                  (setq thisc i)
                  (setq sp (1+ sp))))
               ((= op 178)
                (when (or (< sp 1) (> arg (1- sp))) (nelisp-aot--refuse "stack-set range"))
                (setq sp (1- sp)))
               ((memq op '(64 65 57 58 59 60 75 83 84 159 162 163 71))
                (when (< sp 1) (nelisp-aot--refuse "unary underflow")))
               ((memq op '(66 61 56 85 86 87 88 89 158 164 62 78 154 166))
                (when (< sp 2) (nelisp-aot--refuse "binary underflow")) (setq sp (1- sp)))
               ((or (<= 67 op 70) (= op 175))
                (let ((k (if (= op 175) arg (- op 66))))
                  (when (< k 1) (nelisp-aot--refuse "listN of nothing"))
                  (when (< sp k) (nelisp-aot--refuse "listN underflow"))
                  (setq sp (- sp (1- k)))))
               ((<= 32 op 37)
                (let ((n (- op 32)))
                  (when (< sp (1+ n)) (nelisp-aot--refuse "call underflow"))
                  (setq sp (- sp n))))
               ((= op 135)
                (when (< sp 1) (nelisp-aot--refuse "return underflow"))
                (when ctx (nelisp-aot--refuse "return inside handler region"))
                (throw 'done nil))
               ((= op 49)
                (when (< sp 1) (nelisp-aot--refuse "pushconditioncase underflow"))
                (when ctx (nelisp-aot--refuse "nested handler"))
                (setq sp (1- sp))
                (push arg leaders) (push (list arg (1+ sp) nil bd) work)
                (setq ctx (cons arg sp)))
               ((= op 48)
                (unless ctx (nelisp-aot--refuse "pophandler without handler"))
                (setq ctx nil))
               ((= op 183)
                (when (< sp 2) (nelisp-aot--refuse "switch underflow"))
                (let ((tab (and lastc (aref consts lastc))) (targets nil))
                  (unless (hash-table-p tab) (nelisp-aot--refuse "switch table is not a constant"))
                  (maphash (lambda (_k v)
                             (unless (and (integerp v) (> v pc)) (nelisp-aot--refuse "switch target"))
                             (push v targets))
                           tab)
                  (setq targets (delete-dups targets))
                  (push (cons pc targets) switches)
                  (setq sp (- sp 2))
                  (dolist (tg targets) (push tg leaders) (push (list tg sp ctx bd) work))
                  (push next leaders) (push (list next sp ctx bd) work)
                  (throw 'done nil)))
               ((memq op '(130 131 132 133 134))
                (when (and (/= op 130) (< sp 1)) (nelisp-aot--refuse "branch underflow"))
                (when (memq op '(131 132)) (setq sp (1- sp)))
                (push arg leaders) (push (list arg sp ctx bd) work)
                (when (memq op '(133 134)) (setq sp (1- sp)))
                (if (= op 130) (throw 'done nil) (push next leaders)))
               (t (nelisp-aot--refuse "unsupported opcode %d at %d" op pc)))
              (setq lastc thisc)
              (setq maxsp (max maxsp sp))
              (when (> sp depth) (nelisp-aot--refuse "stack deeper than declared"))
              (setq pc next))))))
    (list sps (sort (delete-dups leaders) #'<) maxsp ctxs switches bds maxbd)))


(defvar nelisp-aot--direct nil
  "Alist (SYMBOL ID MANDATORY MAXARGS) of functions with a generated `wf_aot_ID'.")

(defun nelisp-aot--direct-for (sym n)
  "The id of the AOT function SYM when it accepts N arguments, else nil."
  (let ((e (assq sym nelisp-aot--direct)))
    (and e (<= (nth 2 e) n) (<= n (nth 3 e)) (nth 1 e))))

(defconst nelisp-aot--fail '(seq (setq fail 1) (setq blk -1)))

(defvar nelisp-aot--leaf nil
  "Plist for the leaf fast path of `macroexp--expand-all' call sites, or nil.
Keys :e :mm :m1 are the install ids of macroexp--expand-all,
macroexp-macroexpand and macroexpand-1; :e-mm is the constants index of
macroexp-macroexpand in the first, :mm-m1 and :mm-env those of macroexpand-1
and macroexpand-all-environment in the second.  Set once by
`nelisp-aot-bytecode--objects' (nil unless all three rows translate).")

(defconst nelisp-aot--leaf-symbols t
  "Non-nil: the leaf fast path also answers symbols (nil, t, keywords, plain), not
only non-symbol atoms.  See target/ai/s11-design.md for the proof.")

(defun nelisp-aot--leaf-info (rows)
  "The `nelisp-aot--leaf' plist for the translated ROWS, or nil."
  (cl-flet ((row (name) (cl-find name rows :key #'cadr)))
    (let* ((e (row 'macroexp--expand-all)) (mm (row 'macroexp-macroexpand))
           (m1 (row 'macroexpand-1)))
      (when (and e mm m1)
        (let ((e-mm (cl-position 'macroexp-macroexpand (aref (nth 3 e) 2)))
              (mm-m1 (cl-position 'macroexpand-1 (aref (nth 3 mm) 2)))
              (mm-env (cl-position 'macroexpand-all-environment (aref (nth 3 mm) 2))))
          (when (and e-mm mm-m1 mm-env)
            (list :e (nth 0 e) :mm (nth 0 mm) :m1 (nth 0 m1)
                  :e-mm e-mm :mm-m1 mm-m1 :mm-env mm-env)))))))


;; Plain-function head fast paths (lever 1, target/ai/A-design.md).
(defvar nelisp-aot--plain nil
  "Plist for the plain-head fast paths, or nil.
Keys :mm :m1 are the install ids of macroexp-macroexpand and macroexpand-1;
:mm-m1 and :mm-swp are the constants indexes of macroexpand-1 and
symbol-with-pos-p in the first, :m1-fb and :m1-adl those of fboundp and
autoload-do-load in the second.  Set once by `nelisp-aot-bytecode--objects'
\(nil unless both rows translate and every constant is present).")

(defconst nelisp-aot--plain-state-slot 200
  "Byte offset in `nl_aot_state' of the last validated function epoch + 1.")

(defun nelisp-aot--plain-info (rows)
  "The `nelisp-aot--plain' plist for the translated ROWS, or nil."
  (cl-flet ((row (name) (cl-find name rows :key #'cadr)))
    (let* ((mm (row 'macroexp-macroexpand)) (m1 (row 'macroexpand-1)))
      (when (and mm m1)
        (let ((mm-m1 (cl-position 'macroexpand-1 (aref (nth 3 mm) 2)))
              (mm-swp (cl-position 'symbol-with-pos-p (aref (nth 3 mm) 2)))
              (m1-fb (cl-position 'fboundp (aref (nth 3 m1) 2)))
              (m1-adl (cl-position 'autoload-do-load (aref (nth 3 m1) 2)))
              (m1-mac (cl-position 'macro (aref (nth 3 m1) 2))))
          (when (and mm-m1 mm-swp m1-fb m1-adl)
            (list :mm (nth 0 mm) :m1 (nth 0 m1)
                  :mm-m1 mm-m1 :mm-swp mm-swp :m1-fb m1-fb :m1-adl m1-adl
                  :m1-mac m1-mac)))))))

;;;; Native-locals code generation (stage 4c).
;;
;; The bytecode operand stack lives in DSL locals x0..xN (one per stack
;; depth); there is no rooted VM frame.  The collector scans the native stack
;; conservatively on the main thread, so a local is a root.  Slow operations
;; copy their operands into a small per-activation block `xb' (allocated on
;; first use, held by a local so it is scanned too) and reuse the VM helpers
;; that take a word vector.  Dynamic bindings keep {name, saved, kind} in
;; locals bn/bv/bg at the static binding depth.

(defvar nelisp-aot--ctxs nil "Per-pc condition-case region (HANDLER-PC . SAVED-SP) or nil.")
(defvar nelisp-aot--switches nil "Alist switch pc -> target pcs.")
(defvar nelisp-aot--bds nil "Per-pc dynamic binding depth.")
(defvar nelisp-aot--codelen 0)
(defvar nelisp-aot--maxarr 2 "Largest operand count a slow path put in the block.")
(defconst nelisp-aot--prof (equal (getenv "NELISP_AOT_PROF") "1")
  "Build-time profiling switch: per-site counters of the slow/generic operations.")
(defconst nelisp-aot--lw (if nelisp-aot--prof 136 8)
  "Words of the table vector between the entry counters and the seal.")
(defvar nelisp-aot--sites nil "Reversed list of (FUNCTION . LABEL) per profiled site.")
(defvar nelisp-aot--curname nil "Name of the function being translated (profiling labels).")
(defun nelisp-aot--site (label)
  "A form counting one execution of a site labelled LABEL (0 unless profiling)."
  (if (not nelisp-aot--prof) 0
    (push (cons nelisp-aot--curname label) nelisp-aot--sites)
    `(wf_aot_prof ,(1- (length nelisp-aot--sites)))))
(defconst nelisp-aot--obj-base 208 "Offset in `nl_aot_state' of the 16 installed object words.")
(defconst nelisp-aot--cd-base 336 "Offset in `nl_aot_state' of the 16 constants data addresses.")
(defun nelisp-aot--subst-l (form)
  "Substitute the table layout words %L% and %HL2% in the helper FORM."
  (cl-subst nelisp-aot--obj-base '%OB%
           (cl-subst nelisp-aot--cd-base '%CB%
                     (cl-subst (/ nelisp-aot--lw 2) '%HL2% (cl-subst nelisp-aot--lw '%L% form)))))
(defvar nelisp-aot--k 0 "Number of installed AOT rows (counter slots start after the objects).")

(defun nelisp-aot--x (i)
  "The DSL local holding operand stack slot I."
  (intern (format "x%d" i)))
;; The operand block is a rooted WORD frame on the root stack (LIFO, released at
;; the function's single exit); the 160-byte view scratch (+128 a name buffer) is a
;; separate heap block allocated only by the operations that need views.
(defconst nelisp-aot--ensure
  '(if (= xb 0)
       (seq (setq xbm (nl_root_mark env))
            (setq xb (nl_root_frame env %XBW%))
            (if (= xb 0)
                (seq (setq xbm 0) (setq xb (alloc-bytes (* %XBW% 8) 8)))
              0))
     0))
(defconst nelisp-aot--scr
  '(seq (if (= scb 0) (setq scb (wf_aot_xb 160 0)) 0) scb))
(defconst nelisp-aot--gc-poll '(if (< (ptr-read-u64 (data-addr nl_gc_until) 0) 0) (wf_bytecode_poll) 0))
(defconst nelisp-aot--back-poll
  '(seq (setq bec (+ bec 1))
        (if (>= bec 255) (seq (setq bec 0) (wf_bytecode_poll)) 0)))

(defun nelisp-aot--fail-form (ctx leaders)
  "Failure continuation: exit with the signal, or enter the handler of CTX."
  (if ctx
      `(let* ((cc (wf_aot_catch env cnd)))
         (if (/= cc 0)
             (seq (setq ,(nelisp-aot--x (cdr ctx)) cc) (setq fail 2)
                  (setq blk ,(cl-position (car ctx) leaders)))
           ,nelisp-aot--fail))
    nelisp-aot--fail))

(defun nelisp-aot--slow (sp k call failf &optional label)
  "Run CALL (0 = ok) on the K operands ending below SP copied to block words
0..K-1; the result (block word 0) replaces operand SP-K."
  (setq nelisp-aot--maxarr (max nelisp-aot--maxarr k))
  `(seq ,nelisp-aot--ensure
        ,(nelisp-aot--site (or label (let ((txt (format "%S" call))) (substring txt 0 (min 50 (length txt))))))
        ,@(let ((j -1))
            (mapcar (lambda (_e) (setq j (1+ j))
                      `(ptr-write-u64 xb ,(* j 8) ,(nelisp-aot--x (+ (- sp k) j))))
                    (make-list k nil)))
        (if (= ,call 0) (setq ,(nelisp-aot--x (- sp k)) (ptr-read-u64 xb 0)) ,failf)))

(defun nelisp-aot--named (sp k name failf)
  "Call builtin NAME on K operands through the VM's named-primitive route."
  (progn
    (nelisp-aot--slow sp k `(seq ,@(let ((i -1))
                                     (mapcar (lambda (c) (setq i (1+ i)) `(ptr-write-u8 (+ ,nelisp-aot--scr 128) ,i ,c))
                                             (string-to-list name)))
                                 (wf_bytecode_call_named env xb ,k ,k (+ ,nelisp-aot--scr 128) ,(length name)))
                      failf (concat "named:" name))))

(defun nelisp-aot--undo (j)
  "Undo dynamic binding J (newest first by the caller)."
  (let ((bn (intern (format "bn%d" j))) (bv (intern (format "bv%d" j))) (bg (intern (format "bg%d" j))))
    `(if (= ,bg 0)
         (seq (if (= (logand ,bv 1) 0) (wf_dirty) 0)
              (wf_bytecode_w_lean_store ,bn ,bv))
       (wf_bytecode_unbind (+ env 32) 1))))

(defun nelisp-aot--emit-block (insns sps leaders start consts)
  "Return the DSL form for the block beginning at START."
  (let* ((pc start) (ops nil) (term nil) (kn (make-hash-table))
         (scr nelisp-aot--scr))
    (cl-flet ((x (i) (nelisp-aot--x i)))
      (while (not term)
        (let* ((ins (aref insns pc)) (op (car ins)) (arg (cadr ins)) (len (nth 2 ins))
               (sp (aref sps pc)) (next (+ pc len)) (top (1- sp))
               (bd (aref nelisp-aot--bds pc))
               (failf (nelisp-aot--fail-form (aref nelisp-aot--ctxs pc) leaders)))
          (cl-flet ((add (form &optional may-fail) (push (list form may-fail) ops)))
            (cond
             ((<= 1 op 7)
              (let ((n (if (<= op 5) op arg)))
                (add `(setq ,(x sp) ,(x (- sp 1 n))))))
             ((= op 137) (add `(setq ,(x sp) ,(x top))))
             ((= op 136) nil)
             ((or (= op 129) (>= op 192))
              (let ((i (if (= op 129) arg (- op 192))))
                (add `(setq ,(x sp) (ptr-read-u64 cdata ,(* i 8))))))
             ((= op 178) (add `(setq ,(x (- sp 1 arg)) ,(x top))))
             ((memq op '(64 65))
              (add `(let* ((w ,(x top)))
                      (if ,(nelisp-value-layout-word-test :cons 'w)
                          (setq ,(x top) ,(nelisp-value-layout-cons-load 'w (= op 65)))
                        (if (= (wf_bytecode_w_consp w) 1)
                            (setq ,(x top) (,(if (= op 64) 'nl_cons_car_word 'nl_cons_cdr_word) w))
                          (if (= (wf_bytecode_w_nilp w) 1)
                              (setq ,(x top) ,(nelisp-value-layout-constant :nil))
                            (seq (bf_wrong_type_listp (wf_bytecode_w_view w (alloc-bytes (vw-slot) 8)))
                                 ,failf)))))
                   t))
             ((memq op '(162 163))
              (add `(let* ((w ,(x top)))
                      (setq ,(x top)
                            (if ,(nelisp-value-layout-word-test :cons 'w) ,(nelisp-value-layout-cons-load 'w (= op 163))
                              (if (= (wf_bytecode_w_consp w) 1)
                                  (,(if (= op 162) 'nl_cons_car_word 'nl_cons_cdr_word) w)
                                ,(nelisp-value-layout-constant :nil)))))))
             ((= op 58)
              (add `(let* ((w ,(x top)))
                      (setq ,(x top) (if (vw-is cons w) (vw-t)
                                       (if (= (wf_bytecode_w_consp w) 1) (vw-t) (vw-nil)))))))
             ((= op 59)
              ;; stringp: the VM's own predicate on a view of the word.
              (add `(let* ((w ,(x top)))
                      (setq ,(x top)
                            (if (if (vw-is fixnum w) 1 (if (vw-is cons w) 1 (vw-is nil w))) (vw-nil)
                              (if (vw-is t w) (vw-nil)
                                (if (= (wf_bytecode_predicate 59 (wf_bytecode_w_view w ,scr)) 1) (vw-t) (vw-nil))))))))
             ((= op 60)
              (add `(let* ((w ,(x top)))
                      (setq ,(x top) (if (vw-is nil w) (vw-t)
                                       (if (vw-is cons w) (vw-t)
                                         (if (= (wf_bytecode_w_nilp w) 1) (vw-t)
                                           (if (= (wf_bytecode_w_consp w) 1) (vw-t) (vw-nil)))))))))
             ((= op 57)
              (add `(let* ((w ,(x top)))
                      (setq ,(x top)
                            (if (if (vw-is nil w) 1 (vw-is t w)) (vw-t)
                              (if (vw-is fixnum w) (vw-nil)
                                (if (vw-is vectorlike w)
                                    ;; vectorlike word: kind 4/16 symbol, kind 19 positioned
                                    ;; symbol (as `wf_bytecode_predicate' answers), else not.
                                    (let* ((k (logand (ptr-read-u8 w (vw-off vectorlike 0 w)) 63)))
                                      (if (if (= k 4) 1 (= k 16)) (vw-t)
                                        (if (= k 19) (if (= (nl_positioned_flag 0) 1) (vw-t) (vw-nil)) (vw-nil))))
                                  (if (vw-is cons w) (vw-nil)
                                    (if (vw-is view w)
                                        ;; a legacy box is its own view: no copy
                                        (if (= (wf_bytecode_predicate 57 w) 1) (vw-t) (vw-nil))
                                      (if (= (wf_bytecode_predicate
                                              57 (wf_bytecode_w_view w (alloc-bytes (vw-slot) 8))) 1)
                                          (vw-t) (vw-nil)))))))))))
             ((= op 66)
              (add `(setq ,(x (- sp 2)) (wf_bytecode_w_cons2 ,(x (- sp 2)) ,(x top)))))
             ((= op 61)
              (add `(let* ((a ,(x (- sp 2))) (b ,(x top)))
                      (setq ,(x (- sp 2)) (if (= a b) (vw-t) (if (= (wf_aot_eq a b) 1) (vw-t) (vw-nil)))))))
             ((memq op '(75 158))
              (let ((k (if (= op 75) 1 2)))
                (add `(let* ((r ,(if (= op 75)
                                     `(wf_aot_symfn env ,(x top))
                                   `(wf_aot_assq ,(x (- sp 2)) ,(x top)))))
                        (if (/= r 0) (setq ,(x (- sp k)) r)
                          ,(nelisp-aot--slow sp k `(wf_bytecode_call_primitive env xb ,k ,op) failf)))
                     t)))
             ((= op 164)
              (add `(let* ((r (wf_aot_nconc2 ,(x (- sp 2)) ,(x top))))
                      (if (/= r 0) (setq ,(x (- sp 2)) r)
                        ,(nelisp-aot--slow sp 2 `(wf_bytecode_nconc2 env xb 2 ,scr) failf)))
                   t))
             ((= op 159)
              (add `(let* ((r (wf_aot_nreverse ,(x top))))
                      (if (/= r 0) (setq ,(x top) r)
                        ,(nelisp-aot--slow sp 1 `(wf_bytecode_w_boxed env xb 1 1 159 ,scr) failf)))
                   t))
             ((memq op '(83 84))
              (add `(let* ((a ,(x top))
                           (r (if (vw-is fixnum a)
                                  (wf_bytecode_w_fix (,(if (= op 83) '- '+) (vw-fixnum-sar a) 1)) -1)))
                      (if (/= r -1) (setq ,(x top) r)
                        ,(nelisp-aot--slow sp 1 `(wf_bytecode_call_primitive env xb 1 ,op) failf)))
                   t))
             ((= op 85)
              (add `(let* ((a ,(x (- sp 2))) (b ,(x top)))
                      (if (if (vw-is fixnum a) (vw-is fixnum b) 0)
                          (setq ,(x (- sp 2)) (if (= a b) (vw-t) (vw-nil)))
                        ,(nelisp-aot--slow sp 2 `(wf_bytecode_call_primitive env xb 2 85) failf)))
                   t))
             ((memq op '(86 87 88 89))
              ;; Fixnum comparison: tagged words order like their values.
              (add `(let* ((a ,(x (- sp 2))) (b ,(x top)))
                      (if (if (vw-is fixnum a) (vw-is fixnum b) 0)
                          (setq ,(x (- sp 2)) (if (,(pcase op (86 '>) (87 '<) (88 '<=) (_ '>=)) a b) (vw-t) (vw-nil)))
                        ,(nelisp-aot--slow sp 2 `(wf_bytecode_call_primitive env xb 2 ,op) failf)))
                   t))
             ((= op 166)
              (add (nelisp-aot--slow sp 2 `(if (= (wf_bytecode_small_arithmetic xb 2 166) 0) 0
                                            (wf_bytecode_w_boxed env xb 2 2 166 ,scr))
                                     failf)
                   t))
             ((= op 71) (add (nelisp-aot--named sp 1 "length" failf) t))
             ((= op 56)
              ;; (nth N LIST): walk a proper prefix inline; anything else takes the named call.
              (add `(let* ((n ,(x (- sp 2))) (r ,(x top)) (nn (vw-fixnum-sar n)) (ok (if (vw-is fixnum n) (if (>= nn 0) 1 0) 0)))
                      (seq (while (if (= ok 1) (> nn 0) 0)
                             (if (= (wf_bytecode_w_consp r) 1)
                                 (seq (setq r (nl_cons_cdr_word r)) (setq nn (- nn 1)))
                               (setq ok 0)))
                           (if (if (= ok 1) (= (wf_bytecode_w_consp r) 1) 0)
                               (setq ,(x (- sp 2)) (nl_cons_car_word r))
                             ,(nelisp-aot--named sp 2 "nth" failf))))
                   t))
             ((= op 154) (add (nelisp-aot--named sp 2 "equal" failf) t))
             ((= op 78)
              (add `(let* ((r (wf_bytecode_w_get_fast ,(x (- sp 2)) ,(x top))))
                      (if (/= r 0) (setq ,(x (- sp 2)) r)
                        ,(nelisp-aot--named sp 2 "get" failf)))
                   t))
             ((= op 62)
              (add `(let* ((r (wf_bytecode_w_memq_fast ,(x (- sp 2)) ,(x top))))
                      (if (/= r 0) (setq ,(x (- sp 2)) r)
                        ,(nelisp-aot--named sp 2 "memq" failf)))
                   t))
             ((or (<= 67 op 70) (= op 175))
              (let* ((k (if (= op 175) arg (- op 66))) (form (nelisp-value-layout-constant :nil)))
                (dotimes (j k)
                  (setq form `(wf_bytecode_w_cons2 ,(x (- sp 1 j)) ,form)))
                (add `(setq ,(x (- sp k)) ,form))))
             ((<= 32 op 37)
              (let* ((n (- op 32)) (fi (- sp n 1)) (callee (gethash fi kn))
                     (did (and callee (nelisp-aot--direct-for callee n)))
                     (generic
                      (progn
                        (setq nelisp-aot--maxarr (max nelisp-aot--maxarr (1+ n)))
                        `(seq ,nelisp-aot--gc-poll
                              ,nelisp-aot--ensure
                              ,(nelisp-aot--site (format "call:%s" (or callee "dyn")))
                              ,@(let ((j -1))
                                  (mapcar (lambda (_e) (setq j (1+ j))
                                            `(ptr-write-u64 xb ,(* j 8) ,(x (+ fi j))))
                                          (make-list (1+ n) nil)))
                              ;; Leaf subrs (symbol-with-pos-p, fboundp, ...) first, as the VM's
                              ;; call arm does (`wf_bytecode_call_subr'): 0 done, 1 signalled, 2 not a leaf.
                              (let* ((ll (wf_bytecode_call_leaf env xb 0 ,n (ptr-read-u64 xb 0))))
                                (if (= ll 0) (setq ,(x fi) (ptr-read-u64 xb 0))
                                  (if (= ll 1) ,failf
                                    (let* ((lr (wf_aot_lean_call env xb ,n)))
                                      (if (= lr 0) (setq ,(x fi) (ptr-read-u64 xb 0))
                                        (if (= lr 1) ,failf
                                          (if (= (wf_bytecode_call env xb ,(1+ n) ,n 0 1) 0)
                                              (setq ,(x fi) (ptr-read-u64 xb 0))
                                            ,failf)))))))))))
                ;; (autoload-do-load FUNDEF ...) with the constant callee symbol: GNU's C
                ;; `Fautoload_do_load' returns FUNDEF unless (car-safe FUNDEF) is `autoload'.
                ;; `wf_aot_adl' answers 1 only when the callee's live function cell is still
                ;; the captured prelude object and FUNDEF is no autoload form; otherwise the
                ;; generic call (redefinition, advice, a real autoload) runs as before.
                (when (and (eq callee 'autoload-do-load) (<= 1 n 3))
                  (setq generic
                        `(if (= (wf_aot_adl ,(x fi) ,(x (+ fi 1))) 1)
                             (setq ,(x fi) ,(x (+ fi 1)))
                           ,generic)))
                ;; Leaf subrs with an inline fast path (`wf_aot_swp', `wf_aot_fb'): 0 declines
                ;; (redefinition, advice, an unusual argument word) to the generic call.
                (when (and (eq callee 'symbol-with-pos-p) (= n 1))
                  (setq generic
                        `(let* ((sw (wf_aot_swp env ,(x fi) ,(x (+ fi 1)))))
                           (if (/= sw 0) (setq ,(x fi) sw) ,generic))))
                (when (and (eq callee 'fboundp) (= n 1))
                  (setq generic
                        `(let* ((sw (wf_aot_fb env ,(x fi) ,(x (+ fi 1)))))
                           (if (/= sw 0) (setq ,(x fi) sw) ,generic))))
                (add (if did
                         (let* ((e (assq callee nelisp-aot--direct)) (maxargs (nth 3 e)))
                           `(if (= (wf_aot_gd ,(x fi) ,(+ nelisp-aot--obj-base (* did 8))) 1)
                                ,(let ((direct
                                        `(let* ((r (,(intern (format "wf_aot_%d" did)) env
                                                    ,@(append (mapcar (lambda (j) (x (+ fi 1 j))) (number-sequence 0 (1- n)))
                                                              (make-list (- maxargs n) '(vw-nil))))))
                                           (if (= r 0) ,failf (setq ,(x fi) r)))))
                                   ;; (macroexp--expand-all ATOM) is ATOM while the chain is the
                                   ;; original one (`wf_aot_leaf', target/ai/s11-design.md).
                                   (cond
                                    ((and nelisp-aot--leaf (eq callee 'macroexp--expand-all) (= n 1))
                                     `(if (= (wf_aot_leaf env ,(x (+ fi 1))) 1)
                                          (setq ,(x fi) ,(x (+ fi 1)))
                                        ,direct))
                                    ;; (macroexp-macroexpand FORM nil) is FORM for a plain-function
                                    ;; head while the chain is the original one (`wf_aot_mm').
                                    ((and nelisp-aot--plain (eq callee 'macroexp-macroexpand) (= n 2))
                                     `(if (= (wf_aot_mm env ,(x (+ fi 1)) ,(x (+ fi 2))) 1)
                                          (setq ,(x fi) ,(x (+ fi 1)))
                                        ,direct))
                                    ;; (function-get F PROP) for an interned symbol F with a plain
                                    ;; function cell, read from the live plist (`wf_aot_fg').
                                    ((and nelisp-aot--plain (eq callee 'function-get) (= n 2))
                                     `(let* ((fgr (wf_aot_fg env ,(x (+ fi 1)) ,(x (+ fi 2)))))
                                        (if (/= fgr 0) (setq ,(x fi) fgr) ,direct)))
                                    (t direct)))
                              ,generic))
                       generic)
                     t)))
             ((= op 135)
              (setq term `(seq (setq res ,(x top)) (setq blk -1))))
             ((= op 130)
              (setq term (if (<= arg pc)
                             `(seq ,nelisp-aot--back-poll (setq blk ,(cl-position arg leaders)))
                           `(setq blk ,(cl-position arg leaders)))))
             ((memq op '(131 132))
              (let* ((nilp `(= (wf_bytecode_w_nilp ,(x top)) 1))
                     (tgt (cl-position arg leaders)) (fall (cl-position next leaders))
                     (jump-when (if (= op 131) nilp `(= ,nilp 0)))
                     (jump (if (<= arg pc) `(seq ,nelisp-aot--back-poll (setq blk ,tgt)) `(setq blk ,tgt))))
                (setq term `(if ,jump-when ,jump (setq blk ,fall)))))
             ((memq op '(133 134))
              ;; goto-if-nil-else-pop / goto-if-non-nil-else-pop: the jump keeps the value.
              (let* ((nilp `(= (wf_bytecode_w_nilp ,(x top)) 1))
                     (tgt (cl-position arg leaders)) (fall (cl-position next leaders))
                     (jump (if (<= arg pc) `(seq ,nelisp-aot--back-poll (setq blk ,tgt)) `(setq blk ,tgt))))
                (setq term (if (= op 133)
                               `(if ,nilp ,jump (setq blk ,fall))
                             `(if ,nilp (setq blk ,fall) ,jump)))))
             ((<= 8 op 15)
              (let ((i (nelisp-aot--var-index op arg)))
                (add `(let* ((nm (ptr-read-u64 cdata ,(* i 8)))
                             (g (extern-call nl_gv_fast env nm)))
                        (if (if (= g -1) 1 (= g 2))
                            (seq ,nelisp-aot--ensure
                                 (if (= (wf_bytecode_w_varref env nm xb (+ ,scr 96)) 0)
                                     (setq ,(x sp) (ptr-read-u64 xb 0))
                                   ,failf))
                          (setq ,(x sp) g)))
                     t)))
             ((<= 16 op 23)
              (let ((i (nelisp-aot--var-index op arg)))
                (add `(seq ,nelisp-aot--ensure
                           (if (= (bf_set_dynamic_value env (ptr-read-u64 cdata ,(* i 8))
                                                        (wf_bytecode_w_view ,(x top) ,scr)) 0)
                               0 ,failf))
                     t)))
             ((<= 24 op 31)
              (let* ((i (nelisp-aot--var-index op arg))
                     (bn (intern (format "bn%d" bd))) (bv (intern (format "bv%d" bd)))
                     (bg (intern (format "bg%d" bd))))
                (add `(let* ((sym (ptr-read-u64 cdata ,(* i 8))) (val ,(x top))
                             (sv (wf_aot_lean_bind env sym val)))
                        (if (/= sv 0)
                            (seq (setq ,bn sym) (setq ,bv sv) (setq ,bg 0) (setq nb ,(1+ bd)))
                          (seq ,nelisp-aot--ensure
                               (if (= (wf_bytecode_varbind env sym (wf_bytecode_w_view val ,scr)) 0)
                                   (seq (setq ,bg 1) (setq nb ,(1+ bd)))
                                 ,failf))))
                     t)))
             ((<= 40 op 47)
              (let ((n (nelisp-aot--var-index op arg)))
                (add `(seq ,@(mapcar #'nelisp-aot--undo (number-sequence (1- bd) (- bd n) -1))
                           (setq nb ,(- bd n))))))
             ((= op 182)
              (when (/= (logand arg 128) 0)
                (add `(setq ,(x (- sp 1 (logand arg 127))) ,(x top)))))
             ((= op 49) (add `(setq cnd ,(x top))))
             ((= op 48) nil)
             ((= op 183)
              (let* ((targets (cdr (assq pc nelisp-aot--switches)))
                     (fall (cl-position next leaders))
                     (form `(setq blk ,fall)))
                (setq nelisp-aot--maxarr (max nelisp-aot--maxarr 2))
                (dolist (tg targets)
                  (setq form `(if (= tg ,tg) (setq blk ,(cl-position tg leaders)) ,form)))
                (setq term `(let* ((tg (let* ((r (wf_aot_switch ,(x (- sp 2)) ,(x (- sp 1))
                                                                ,nelisp-aot--codelen)))
                                         (if (/= r -3) r
                                           (seq ,nelisp-aot--ensure
                                                (ptr-write-u64 xb 0 ,(x (- sp 2)))
                                                (ptr-write-u64 xb 8 ,(x (- sp 1)))
                                                (wf_bytecode_switch xb 2 ,nelisp-aot--codelen ,scr))))))
                              ,form))))
             (t (nelisp-aot--refuse "emit: opcode %d" op))))
          ;; Track which stack slots hold a constant symbol (call-site targets).
          (cond ((or (= op 129) (>= op 192))
                 (let ((c (aref consts (if (= op 129) arg (- op 192)))))
                   (if (and c (not (eq c t)) (symbolp c)) (puthash sp c kn) (remhash sp kn))))
                ((= op 178) (remhash (- sp 1 arg) kn))
                ((memq op '(136 130 131 132 135)) nil)
                (t (let ((ns (and (< next (length sps)) (aref sps next))))
                     (when ns (remhash (1- ns) kn)))))
          (setq pc next)
          (when (and (not term) (memq pc leaders))
            (setq term `(setq blk ,(cl-position pc leaders))))))
      (let ((form term))
        (dolist (o ops)                 ; ops is reversed: last op first
          (setq form (if (cadr o)
                         `(seq ,(car o) (if (= fail 0) ,form 0))
                       `(seq ,(car o) ,form))))
        form))))

;; Prototype (slice 9): inline single-predecessor blocks into their predecessor and drop
;; unused per-activation locals.
(defun nelisp-aot--mentions (form sym)
  "Non-nil when the symbol SYM occurs anywhere in FORM."
  (cond ((eq form sym) t)
        ((consp form) (or (nelisp-aot--mentions (car form) sym) (nelisp-aot--mentions (cdr form) sym)))
        (t nil)))

(defun nelisp-aot--chain-blocks (vec handler-idxs)
  "Return VEC (block forms by index) with every block that has exactly one
`(setq blk N)' predecessor edge inlined at that edge, and the remaining blocks
renumbered densely.  Block 0 and condition-case handler blocks are kept."
  (let* ((n (length vec)) (cnt (make-vector n 0)) (new (make-vector n nil)) (k 0)
         (max-lisp-eval-depth (max max-lisp-eval-depth 20000)))
    (cl-labels ((edge-p (f) (and (consp f) (eq (car f) 'setq) (eq (cadr f) 'blk)
                                 (integerp (nth 2 f)) (>= (nth 2 f) 0)
                                 (null (nthcdr 3 f))))
                (count (f) (cond ((edge-p f) (cl-incf (aref cnt (nth 2 f))))
                                 ((consp f) (count (car f)) (count (cdr f)))))
                (inl-p (j) (and (> j 0) (= (aref cnt j) 1) (not (memq j handler-idxs))))
                (expand (f) (cond ((edge-p f)
                                   (let ((j (nth 2 f)))
                                     (if (inl-p j) (expand (aref vec j)) `(setq blk ,(aref new j)))))
                                  ((consp f) (cons (expand (car f)) (expand (cdr f))))
                                  (t f))))
      (dotimes (i n) (count (aref vec i)))
      (dotimes (i n) (unless (inl-p i) (aset new i k) (setq k (1+ k))))
      (let ((out nil))
        (dotimes (i n) (unless (inl-p i) (push (expand (aref vec i)) out)))
        (apply #'vector (nreverse out))))))

(defun nelisp-aot-translate (id obj)
  "Return the DSL defun `wf_aot_ID' for the byte-code object OBJ, or refuse."
  (let* ((template (aref obj 0)) (code (aref obj 1)) (consts (aref obj 2)) (depth (aref obj 3)))
    (unless (and (integerp template) (stringp code) (vectorp consts) (integerp depth))
      (nelisp-aot--refuse "not a lexical byte-code object"))
    (when (multibyte-string-p code) (nelisp-aot--refuse "multibyte code"))
    ;; A &rest function takes its rest list as one more argument word (built by the entry wrapper).
    (let* ((nargs (+ (ash template -8) (if (/= (logand template 128) 0) 1 0)))
           (insns (nelisp-aot--decode code))
           (an (nelisp-aot--analyze insns nargs depth consts))
           (sps (nth 0 an)) (leaders (nth 1 an)) (maxsp (nth 2 an))
           (nslots (1+ (max depth maxsp nargs 1)))
           (maxbd (nth 6 an))
           (nelisp-aot--ctxs (nth 3 an)) (nelisp-aot--switches (nth 4 an))
           (nelisp-aot--bds (nth 5 an))
           (nelisp-aot--codelen (length code))
           (nelisp-aot--maxarr 2)
           (handlers (delq nil (mapcar #'car (delete-dups (delq nil (append nelisp-aot--ctxs nil))))))
           (has-handlers (and handlers t))
           (blocks nil) (i 0))
      (when (> nargs 5) (nelisp-aot--refuse "more than 5 arguments"))
      (dolist (l leaders)
        (unless (aref sps l) (nelisp-aot--refuse "leader %d unreachable" l)))
      (dolist (l leaders)
        (push (cons i (nelisp-aot--emit-block insns sps leaders l consts)) blocks)
        (setq i (1+ i)))
      (setq blocks (nreverse blocks))
      (let* ((vec (nelisp-aot--chain-blocks (apply #'vector (mapcar #'cdr blocks))
                                            (mapcar (lambda (h) (cl-position h leaders)) handlers)))
             ;; Balanced decision tree over the block index: O(log n) per transition.
             (dispatch
              (cl-labels ((build (lo hi)
                            (if (= lo hi) (aref vec lo)
                              (let ((mid (/ (+ lo hi 1) 2)))
                                `(if (< blk ,mid) ,(build lo (1- mid)) ,(build mid hi))))))
                (build 0 (1- (length vec)))))
             (m (1+ nelisp-aot--maxarr))
             (body
              `(let* ((rec (ptr-read-u64 env 96)))
                 (if (if (< rec 100) 0 (>= rec (nl_eval_depth_limit env rec)))
                     (seq (wf_bytecode_signal_nesting) 0)
                   (let* (,@(mapcar (lambda (j) (list (nelisp-aot--x j) 0)) (number-sequence nargs (1- nslots)))
                          (res 0) (fail 0) (blk 0)
                          ,@(delq nil (mapcar (lambda (v) (and (or (nelisp-aot--mentions dispatch (car v)) (> maxbd 0)) v))
                                              '((bec 0) (nb 0))))
                          (xb 0) (xbm 0)
                          ,@(delq nil (mapcar (lambda (v) (and (nelisp-aot--mentions dispatch (car v)) v))
                                              '((scb 0) (cnd 0))))
                          (cdata (ptr-read-u64 (data-addr nl_aot_state) ,(+ nelisp-aot--cd-base (* id 8))))
                          ,@(apply #'append
                                   (mapcar (lambda (j) (list (list (intern (format "bn%d" j)) 0)
                                                             (list (intern (format "bv%d" j)) 0)
                                                             (list (intern (format "bg%d" j)) 0)))
                                           (number-sequence 0 (1- maxbd)))))
                     (seq
                      (ptr-write-u64 env 96 (+ rec 1))
                      ;; Entry counter (4 per entry, fixnum-coded): the observable the regression
                      ;; smoke reads to prove the AOT body ran.  One load, add and store.
                      (let* ((tb (ptr-read-u64 (data-addr nl_aot_state) 96)))
                        (if (/= tb 0)
                            (let* ((ca (+ tb ,(* (+ nelisp-aot--k id) 8))))
                              (ptr-write-u64 ca 0 (+ (ptr-read-u64 ca 0) (vw-fixnum-delta 1))))
                          0))
                      ,nelisp-aot--gc-poll
                      (while (>= blk 0)
                        ,(if has-handlers `(seq (if (= fail 2) (setq fail 0) 0) ,dispatch) dispatch))
                      ,@(mapcar (lambda (j) `(if (> nb ,j) ,(nelisp-aot--undo j) 0))
                                (number-sequence (1- maxbd) 0 -1))
                      (if (/= xbm 0) (nl_root_release env xbm) 0)
                      (ptr-write-u64 env 96 rec)
                      (if (= fail 0) res 0)))))))
        (setq body (cl-subst m '%XBW% body))
        `(defun ,(intern (format "wf_aot_%d" id)) (env ,@(mapcar #'nelisp-aot--x (number-sequence 0 (1- nargs))))
           ,body)))))

(defun nelisp-aot-bytecode--objects ()
  "Return (ID NAME MAKE-FORM OBJ DEFUN) for each translatable build-list entry."
  (let ((text (nelisp-aot-bytecode-macroexp-text)) (rows nil) (nelisp-aot--direct nil))
    ;; Pass 1 finds the translatable functions; pass 2 regenerates the code
    ;; with direct call sites to exactly those.
    (dotimes (pass 2)
      (let ((id 0))
        (setq rows nil nelisp-aot--sites nil)
        (dolist (name nelisp-aot-bytecode-build-list)
          (let* ((mf (nelisp-aot-bytecode--make-form
                      (if (nelisp-aot-bytecode--late-name-p name)
                          (nelisp-aot-bytecode-subr-text name)
                        text)
                      name))
                 (obj (and mf (nelisp-aot-bytecode--object mf))))
            (condition-case err
                (progn
                  (unless obj (nelisp-aot--refuse "no bytecode definition of %s" name))
                  (push (list id name mf obj (let ((nelisp-aot--curname name)) (nelisp-aot-translate id obj))) rows)
                  (setq id (1+ id)))
              (nelisp-aot-refused
               (when (= pass 1) (message "[aot] refused %s: %s" name (cadr err)))))))
        (setq rows (nreverse rows))
        (when (= pass 0)
          (setq nelisp-aot--leaf (nelisp-aot--leaf-info rows))
          (setq nelisp-aot--plain (nelisp-aot--plain-info rows))
          (setq nelisp-aot--k (length rows))
          (setq nelisp-aot--direct
                ;; A &rest row is never called directly: its rest list is built by its entry wrapper.
                (delq nil
                      (mapcar (lambda (r)
                                (let ((tm (aref (nth 3 r) 0)))
                                  (and (= (logand tm 128) 0)
                                       (list (nth 1 r) (nth 0 r) (logand tm 127) (ash tm -8)))))
                              rows))))))
    rows))

(defvar nelisp-aot-bytecode--rows nil "Cache of `nelisp-aot-bytecode-rows'.")
(defun nelisp-aot-bytecode-rows ()
  "The translated rows (computed once), or the symbol `none'."
  (or nelisp-aot-bytecode--rows
      (setq nelisp-aot-bytecode--rows (or (nelisp-aot-bytecode--objects) 'none))))

(defun nelisp-aot-bytecode--live-rows ()
  "The translated rows as a list (nil when nothing was translated)."
  (let ((r (nelisp-aot-bytecode-rows))) (if (eq r 'none) nil r)))

(defun nelisp-aot-bytecode--install-rows (rows &optional table)
  "Emit registration for ROWS, optionally into Lisp variable TABLE."
  (mapconcat
   (lambda (row)
     (let ((mf (nth 2 row)))
       (format "(nelisp--aot-install '%s %d %S %S %S%s)\n"
               (nth 1 row) (nth 0 row) (nth 1 mf) (nth 2 mf) (nth 3 mf)
               (if table (format " %s" table) ""))))
   rows ""))

(defun nelisp-aot-bytecode--replay-source (rows)
  "Emit the identity refresh for byte-code definitions reloaded by the bundle."
  (concat
   "(defun nelisp--aot-refresh-expander-rows ()\n  (when (vectorp nelisp--aot-table)\n    (let ((table (copy-sequence nelisp--aot-table)))\n"
   (mapconcat
    (lambda (row)
      (let ((name (nth 1 row)) (id (nth 0 row)))
        (cond
         ((memq name '(backquote-process
                       macroexp--all-forms macroexp--all-clauses macroexp--expand-all
                       macroexp-macroexpand macroexpand-1))
          ;; The replay image's recursive expander calls are cheaper in the
          ;; threaded VM than through AOT's generic callouts. Keep the Lisp
          ;; function cells and the initial bootstrap AOT table intact.
          (format "    (aset table %d nil)\n" id))
         ((memq name nelisp-aot-bytecode-replay-only-names)
          (nelisp-aot-bytecode--install-rows (list row) 'table))
         (t
          (format "    (let ((ref (aref table %d)))\n      (when (byte-code-function-p ref)\n        (nelisp--aot-install '%s %d (aref ref 0) (aref ref 1) (aref ref 2) table)))\n"
                  id name id)))))
    rows "")
   ;; The native cache holds raw addresses into the current table.
   "      (setq nelisp--aot-table table)\n"
   "      (nelisp--aot-cache-invalidate)\n"
   "      t)))\n"))

(defun nelisp-aot-bytecode--seal-source (k)
  "Boot text capturing `autoload-do-load' and `autoload', then sealing the table.
Lean words 6 and 7 (spare) hold the autoload-do-load object captured when it is
the prelude's byte-code function, and the symbol `autoload'; `wf_aot_sync'
mirrors them for the inline call-site fast path (`wf_aot_adl')."
  (concat
   (format "(let ((f (and (fboundp 'autoload-do-load) (symbol-function 'autoload-do-load))))\n  (when (byte-code-function-p f)\n    (aset nelisp--aot-table %d f)\n    (aset nelisp--aot-table %d 'autoload)))\n"
           (+ 6 (* 2 k)) (+ 7 (* 2 k)))
   (format "(aset nelisp--aot-table %d t)\n" (+ nelisp-aot--lw (* 2 k)))
   "(nelisp--aot-cache-invalidate)\n"))

(defun nelisp-aot-bytecode-late-install-source ()
  "Boot text installing the late rows (subr.el functions) and sealing the table.
Empty when there is no late row (the seal is then part of the install source)."
  (let* ((rows (nelisp-aot-bytecode--live-rows)) (k (length rows))
         (late (cl-remove-if-not (lambda (r) (memq (nth 1 r) nelisp-aot-bytecode-subr-names))
                                 rows)))
    (if (null late) ""
      (concat "\n;; --- nelisp AOT of GNU bytecode: late rows and seal ---\n"
              (nelisp-aot-bytecode--install-rows late)
              (nelisp-aot-bytecode--seal-source k)
              (if (equal (getenv "NELISP_AOT_DEFER") "1")
                  "(defvar nelisp--aot-table-saved nelisp--aot-table)\n(setq nelisp--aot-table nil)\n"
                "")))))

(defun nelisp-aot-bytecode-install-source ()
  "Return boot Lisp text defining the install table and installing each row."
  (let* ((rows (nelisp-aot-bytecode--live-rows)) (k (length rows)))
    (concat
     "\n;; --- nelisp AOT of GNU bytecode: install table (scripts/nelisp-aot-bytecode.el) ---\n"
     (format "(defvar nelisp--aot-table (make-vector %d %s) \"Installed AOT bytecode objects, entry counters, 8 lean-call words (hits, not-bytecode declines, AOT-installed declines, other pre declines, declines in the lean checks, disable flag, 2 spare), then a seal slot.\")\n"
             (+ 1 nelisp-aot--lw (* 2 k)) 0)
     (format "(defvar nelisp--aot-lean-words %d)\n" nelisp-aot--lw)
     (if nelisp-aot--prof
         (format "(defvar nelisp--aot-site-info '%S)\n"
                 (mapcar (lambda (c) (cons (format "%s" (car c)) (cdr c))) (reverse nelisp-aot--sites)))
       "")
     "(defun nelisp--aot-equal (a b)\n"
     "  (cond ((and (hash-table-p a) (hash-table-p b))\n"
     "         (and (= (hash-table-count a) (hash-table-count b))\n"
     "              (let ((ok t))\n"
     "                (maphash (lambda (k v) (unless (equal (gethash k b 'aot-missing) v) (setq ok nil))) a)\n"
     "                ok)))\n"
     "        ((and (vectorp a) (vectorp b))\n"
     "         (and (= (length a) (length b))\n"
     "              (let ((ok t) (i 0))\n"
     "                (while (and ok (< i (length a)))\n"
     "                  (unless (nelisp--aot-equal (aref a i) (aref b i)) (setq ok nil))\n"
     "                  (setq i (1+ i)))\n"
     "                ok)))\n"
     "        (t (equal a b))))\n"
     "(defun nelisp--aot-install (name id arity code consts &optional table)\n"
     "  (let ((f (and (fboundp name) (symbol-function name))))\n"
     ;; A macro row: the expander is the function inside (macro . FN).
     "    (when (eq (car-safe f) 'macro) (setq f (cdr f)))\n"
     "    (if (and (byte-code-function-p f) (eq (aref f 0) arity) (equal (aref f 1) code)\n"
     "             (nelisp--aot-equal (aref f 2) consts))\n"
     "        (progn (aset (or table nelisp--aot-table) id f) t)\n"
     "      nil)))\n"
     ;; The counters start as fixnum 0 and the object slots as nil.
     (if rows
         (format "(let ((i 0)) (while (< i %d) (aset nelisp--aot-table i nil) (setq i (1+ i))))\n" k)
       "")
     (nelisp-aot-bytecode--install-rows
      (cl-remove-if (lambda (r)
                      (or (nelisp-aot-bytecode--late-name-p (nth 1 r))
                          (memq (nth 1 r) nelisp-aot-bytecode-replay-only-names)))
                    rows))
     (nelisp-aot-bytecode--replay-source rows)
     ;; Seal and tag the installed bytecode words before using AOT entry.
     ;; With late rows the seal moves to `nelisp-aot-bytecode-late-install-source'.
     (if (cl-some (lambda (r) (memq (nth 1 r) nelisp-aot-bytecode-subr-names)) rows) ""
       (nelisp-aot-bytecode--seal-source k))
     ;; Debug aid: NELISP_AOT_DEFER=1 builds an image whose AOT table is detached
     ;; (everything runs on the VM); scripts re-enable it from `nelisp--aot-table-saved'.
     (if (and (equal (getenv "NELISP_AOT_DEFER") "1")
              (not (cl-some (lambda (r) (nelisp-aot-bytecode--late-name-p (nth 1 r))) rows)))
         "(defvar nelisp--aot-table-saved nelisp--aot-table)\n(setq nelisp--aot-table nil)\n"
       ""))))


(defun nelisp-aot--leaf-guarded (lo body)
  "DSL form: BODY when FW (a constant callee symbol word) currently has as its
function cell a Subr whose descriptor id byte is LO and the preconditions of
`wf_bytecode_call_leaf' hold (debug policy clear, evaluation depth below the
leaf limit), else 0.  BODY runs only then and must yield a nonzero result word.
FW and ENV are free in BODY."
  `(if (vw-is symbol fw)
       (if (= (logand (ptr-read-u8 fw (vw-off symbol 0)) 63) 4)
           (let* ((cell (ptr-read-u64 fw (vw-off symbol 24))))
             (if (vw-is vectorlike cell)
                 (if (< cell 4096) 0
                   (let* ((hdr (ptr-read-u64 (vw-addr vectorlike cell) 0)))
                     (if (= (logand hdr 63) 20)
                         (if (= (logand (sar hdr 8) 255) ,lo)
                             (if (= (logand (ptr-read-u64 env 112) 3145728) 0)
                                 (let* ((state (ptr-read-u64 env 176)))
                                   (if (= state 0) 0
                                     (if (>= (ptr-read-u64 state 0) 32768) 0 ,body)))
                               0)
                           0)
                       0)))
               0))
         0)
     0))

(defun nelisp-aot--expand-leaf-helper ()
  "The DSL helper `wf_aot_leaf' (list of one defun), or nil without a plan.
\(wf_aot_leaf ENV A) is 1 when (macroexp--expand-all A) may answer A: A is a
non-cons atom (non-symbol atoms only unless `nelisp-aot--leaf-symbols'), the
live function cells of macroexp-macroexpand and macroexpand-1 are exactly the
installed objects (that of macroexp--expand-all is checked by the call site),
and macroexpand-all-environment is nil.  Anything else answers 0."
  (when nelisp-aot--leaf
    (let* ((l nelisp-aot--leaf)
           (st '(data-addr nl_aot_state))
           (off (lambda (k) (+ nelisp-aot--obj-base (* 8 (plist-get l k)))))
           (cd (lambda (k) `(ptr-read-u64 ,st ,(+ nelisp-aot--cd-base (* 8 (plist-get l k)))))))
      (list
       `(defun wf_aot_leaf (env a)
          (let* ((tg (nl_val_tag a)))
            (if ,(if nelisp-aot--leaf-symbols
                     '(= tg 7)
                   '(if (= tg 7) 1
                      (if (< tg 2) 1 (if (= tg 4) 1 (if (= tg 16) 1 (= tg 19))))))
                0
              (let* ((cde ,(funcall cd :e)))
                (if (= cde 0) 0
                  (if (= (wf_aot_gd (ptr-read-u64 cde ,(* 8 (plist-get l :e-mm))) ,(funcall off :mm)) 1)
                      (let* ((cdm ,(funcall cd :mm)))
                        (if (= cdm 0) 0
                          (if (= (wf_aot_gd (ptr-read-u64 cdm ,(* 8 (plist-get l :mm-m1))) ,(funcall off :m1)) 1)
                              (if (= (extern-call nl_gv_fast env (ptr-read-u64 cdm ,(* 8 (plist-get l :mm-env)))) (vw-nil))
                                  1 0)
                            0)))
                    0))))))))))

(defun nelisp-aot--plain-helpers ()
  "The plain-function head helpers (list of defuns), or nil without a plan.
`wf_aot_mm' answers 1 when (macroexp-macroexpand FORM nil) may answer FORM,
`wf_aot_fg' the value of (function-get F PROP) or 0 to decline; both rest on the
live function cell of the head and the epoch-validated guards of
`wf_aot_plain_ok'.  See target/ai/A-design.md."
  (when nelisp-aot--plain
    (let* ((l nelisp-aot--plain)
           (st '(data-addr nl_aot_state))
           (slot nelisp-aot--plain-state-slot)
           (off (lambda (k) (+ nelisp-aot--obj-base (* 8 (plist-get l k)))))
           (cd (lambda (k) `(ptr-read-u64 ,st ,(+ nelisp-aot--cd-base (* 8 (plist-get l k)))))))
      (list
       `(defun wf_aot_plain_car (car)
          ;; 1 when CAR, the car of a cons function cell, is a canonical symbol object
          ;; other than `macro' and `autoload' (the two cars macroexpand-1 acts on).
          ;; Any other representation, or a state not valid for this compaction epoch
          ;; (so the captured words may be absent), declines with 0.
          (if (vw-is symbol car)
              (if (= (logand (ptr-read-u8 car (vw-off symbol 0)) 63) 4)
                  (if (= (ptr-read-u64 ,st 24) (+ (ptr-read-u64 (data-addr nl_mxcache_epoch) 0) 1))
                      (let* ((aw (ptr-read-u64 ,st 192)) (cd1 ,(funcall cd :m1)))
                        (if (= aw 0) 0
                          (if (= cd1 0) 0
                            (if (= car aw) 0
                              ,(if (plist-get l :m1-mac)
                                   `(let* ((mw (ptr-read-u64 cd1 ,(* 8 (plist-get l :m1-mac)))))
                                      (if (= mw 0) 0 (if (= car mw) 0 1)))
                                 0)))))
                    0)
                0)
            0))
       `(defun wf_aot_plain_cell (h)
          ;; 1 when H is an interned symbol object whose function cell holds a heap
          ;; object that is neither a symbol (alias, unbound marker) nor a macro or
          ;; autoload cons: a Subr, byte-code function, or a cons-celled closure whose
          ;; car is not `macro'/`autoload' (see `wf_aot_plain_car').
          (if (vw-is symbol h)
              (if (= (logand (ptr-read-u8 h (vw-off symbol 0)) 63) 4)
                  (let* ((c (ptr-read-u64 h (vw-off symbol 24))))
                    (if (< c 4096) 0
                      (if (vw-is vectorlike c)
                          (let* ((k (logand (ptr-read-u8 c (vw-off vectorlike 0 c)) 63)))
                            (if (= k 4) 0 (if (= k 16) 0 (if (= k 19) 0 1))))
                        (if (vw-is cons c) (wf_aot_plain_car (ptr-read-u64 c (vw-off cons 0)))
                          (if (vw-is view c)
                              (if (= (heap-read-u8 c 0) 7) (wf_aot_plain_car (nl_cons_car_word c)) 0)
                            0)))))
                0)
            0))
       `(defun wf_aot_subr_is (fw lo)
          ;; 1 when FW's live function cell is a Subr whose descriptor id byte is LO.
          (if (vw-is symbol fw)
              (if (= (logand (ptr-read-u8 fw (vw-off symbol 0)) 63) 4)
                  (let* ((cell (ptr-read-u64 fw (vw-off symbol 24))))
                    (if (vw-is vectorlike cell)
                        (if (< cell 4096) 0
                          (let* ((hdr (ptr-read-u64 (vw-addr vectorlike cell) 0)))
                            (if (= (logand hdr 63) 20)
                                (if (= (logand (sar hdr 8) 255) lo) 1 0)
                              0)))
                      0))
                0)
            0))
       `(defun wf_aot_plain_validate (ep)
          ;; Full check of the guards of the skipped chain; on success records EP
          ;; (function epoch + 1) at state+200 and answers 1.  The skipped calls are
          ;; macroexpand-1 (installed object), fboundp and symbol-with-pos-p (original
          ;; Subrs) and autoload-do-load (the captured prelude object).
          (if (= (ptr-read-u64 ,st 24) (+ (ptr-read-u64 (data-addr nl_mxcache_epoch) 0) 1))
                (let* ((cdm ,(funcall cd :mm)) (cd1 ,(funcall cd :m1)))
                  (if (= cdm 0) 0
                    (if (= cd1 0) 0
                      (if (= (wf_aot_gd (ptr-read-u64 cdm ,(* 8 (plist-get l :mm-m1))) ,(funcall off :m1)) 1)
                          (if (= (wf_aot_subr_is (ptr-read-u64 cdm ,(* 8 (plist-get l :mm-swp))) 107) 1)
                              (if (= (wf_aot_subr_is (ptr-read-u64 cd1 ,(* 8 (plist-get l :m1-fb))) 111) 1)
                                  (let* ((aw (ptr-read-u64 ,st 184))
                                         (adl (ptr-read-u64 cd1 ,(* 8 (plist-get l :m1-adl)))))
                                    (if (= aw 0) 0
                                      (if (vw-is symbol adl)
                                          (if (= (logand (ptr-read-u8 adl (vw-off symbol 0)) 63) 4)
                                              (if (= (ptr-read-u64 adl (vw-off symbol 24)) aw)
                                                  (seq (ptr-write-u64 ,st ,slot ep) 1)
                                                0)
                                            0)
                                        0)))
                                0)
                            0)
                        0))))
              0))
       `(defun wf_aot_plain_ok (env)
          ;; 1 when the guards of the skipped chain hold now: the debug policy is
          ;; clear and the last validation is current for the function epoch.
          (if (/= (logand (ptr-read-u64 env 112) 3145728) 0) 0
            (let* ((ep (+ (ptr-read-u64 (data-addr nl_function_epoch) 0) 1)))
              (if (= (ptr-read-u64 ,st ,slot) ep)
                  (if (= (ptr-read-u64 ,st 24) (+ (ptr-read-u64 (data-addr nl_mxcache_epoch) 0) 1)) 1 0)
                (wf_aot_plain_validate ep)))))
       `(defun wf_aot_mm (env form envarg)
          ;; 1 when (macroexp-macroexpand FORM ENVARG) may answer FORM: ENVARG is nil,
          ;; FORM is a cons whose head has a plain function cell and the guards hold.
          (if (/= envarg (vw-nil)) 0
            (if (vw-isnt cons form) 0
              (if (= (wf_aot_plain_cell (ptr-read-u64 (vw-addr cons form) 0)) 0) 0
                (wf_aot_plain_ok env)))))
       `(defun wf_aot_fg (env f prop)
          ;; (function-get F PROP) with AUTOLOAD nil, for an interned symbol F: the
          ;; plist value when non-nil, nil when F's function cell is a plain object
          ;; (the alias loop ends at once), else 0 (decline, nothing done).
          (if (vw-is symbol f)
              (if (= (logand (ptr-read-u8 f (vw-off symbol 0)) 63) 4)
                  (let* ((r (wf_bytecode_w_get_fast f prop)))
                    (if (= r 0) 0
                      (if (/= r (vw-nil)) r
                        (if (= (wf_aot_plain_cell f) 1)
                            (if (= (wf_aot_plain_ok env) 1) (vw-nil) 0)
                          0))))
                0)
            0))))))

(defun nelisp-aot--leaf-helpers ()
  "Inline leaf-subr fast paths for the AOT call sites.
See `wf_aot_swp' and `wf_aot_fb'."
  (append
   (nelisp-aot--expand-leaf-helper)
   (nelisp-aot--plain-helpers)
   (nelisp-aot--leaf-helpers-1)))

(defun nelisp-aot--leaf-helpers-1 ()
  "The `wf_aot_swp' and `wf_aot_fb' leaf helpers."
  (list
   ;; (symbol-with-pos-p A): the :word body answers t iff A's tag is 19.  Immediates and
   ;; conses are never positioned symbols; a vectorlike word is one iff its kind is 19.
   ;; Anything else (a legacy box) answers 0 and takes the generic call.
   `(defun wf_aot_swp (env fw a)
      ,(nelisp-aot--leaf-guarded
        107
        '(if (vw-is immediate a) (vw-nil)
           (if (vw-is cons a) (vw-nil)
             (if (vw-is vectorlike a)
                 (if (= (logand (ptr-read-u8 a (vw-off vectorlike 0 a)) 63) 19) (vw-t) (vw-nil))
               0)))))
   ;; (fboundp A) as `nl_directcall_run' id 94: nil and t are never fbound, a symbol
   ;; object asks the mirror for the live function cell.  Anything else answers 0.
   `(defun wf_aot_fb (env fw a)
      ,(nelisp-aot--leaf-guarded
        111
        '(if (vw-is immediate a)
             (if (vw-is fixnum a) 0 (vw-nil))
           (if (vw-is symbol a)
               (if (if (= (logand (ptr-read-u8 a (vw-off symbol 0)) 63) 4) 1 (= (logand (ptr-read-u8 a (vw-off symbol 0)) 63) 16))
                   (let* ((v (nelisp_env_lookup_function_w (+ env 0) (+ env 64) a 0)))
                     (if (= v (vw-exit)) (vw-exit)
                       (if (= v (vw-decline)) (vw-nil) (if (= (nl_word_tag64 v) 0) (vw-nil) (vw-t)))))
                 0)
             0))))))

(defun nelisp-aot-bytecode-dsl-defuns ()
  "Return the DSL defuns: fixed helpers, call chain and generated functions."
  (let* ((rows (nelisp-aot-bytecode--live-rows)) (k (length rows)))
    (append
     (nelisp-aot--subst-l '((defun wf_aot_cache_invalidate (env)
                              ;; Refresh after publishing or sealing the install table.
                              (seq (ptr-write-u64 (data-addr nl_aot_state) 24 0)
                                   (ptr-write-u64 (data-addr nl_aot_state) 96 0)
                                   (ptr-write-u64 (data-addr nl_aot_state) 176 0)
                                   (let* ((table (wf_aot_vec env)))
                                     (if (= table 0) 0 (wf_aot_sync table 1)))
                                   (vw-t)))
                            (defun wf_aot_eq (a b)
                              ;; Mirrors the VM fast loop's `eq' arm (raw 61): `eq' on two words through
                              ;; the allocation-free word compare (no 32-byte view is allocated for a
                              ;; mixed fixnum/box pair).
                              (wf_bytecode_w_eqw a b))
                            (defun wf_aot_entry_vec (entry)
                              ;; No VM arm.  The table vector WORD held by the cached mirror entry of
                              ;; `nelisp--aot-table', or 0 (same cached-entry read as `nl_fx_tbl_cache').
                              (let* ((w (nl_record_slot_word entry 0)))
                                (if (vw-is vectorlike w)
                                    (if (= (wf_bytecode_w_tag w) 8) w 0)
                                  0)))
                            (defun wf_aot_vec (env)
                              ;; No VM arm.  The table vector WORD, or 0 when the variable is unbound.
                              ;; The mirror entry is cached in `nl_aot_state' and validated by
                              ;; `nl_mxcache_epoch', like `nl_fx_tbl_cache'; the miss path builds the
                              ;; symbol name `nelisp--aot-table' from raw words and looks it up once.
                              (let* ((entry (if (= (ptr-read-u64 (data-addr nl_aot_state) 8)
                                                   (ptr-read-u64 (data-addr nl_mxcache_epoch) 0))
                                                (ptr-read-u64 (data-addr nl_aot_state) 0)
                                              0)))
                                (if (/= entry 0)
                                    (wf_aot_entry_vec entry)
                                  (let* ((buf (alloc-bytes 24 1)) (sym (alloc-bytes (vw-slot) 8)) (val (alloc-bytes (vw-slot) 8)))
                                    (seq
                                     (ptr-write-u64 buf 0 3255381746650998126)
                                     (ptr-write-u64 (+ buf 8) 0 7809911855420567393)
                                     (ptr-write-u64 (+ buf 16) 0 101)
                                     (nl_alloc_symbol buf 17 sym)
                                     (if (/= (nl_env_lookup_val sym env val) 0) 0
                                       (let* ((e (nelisp_mirror_lookup_entry (+ env 0) sym)))
                                         (if (= e 0) 0
                                           (seq (ptr-write-u64 (data-addr nl_aot_state) 0 0)
                                                (ptr-write-u64 (data-addr nl_aot_state) 8
                                                               (ptr-read-u64 (data-addr nl_mxcache_epoch) 0))
                                                (ptr-write-u64 (data-addr nl_aot_state) 0 e)
                                                (wf_aot_entry_vec e))))))))))
                            (defun wf_aot_lean_bind (env name valw)
                              ;; Mirrors `wf_bytecode_w_lean_bind' (the varbind arms, raw 24-31).  The
                              ;; saved value WORD (never 0) when bound in place; 0 when NAME needs the
                              ;; general binder (nothing done).  w3spec: a shallow binding is a fixed
                              ;; {NAME, SAVED} record kept in native locals by the caller (the VM keeps
                              ;; it in its AUX block), no consing and no lookup: an interned symbol WORD
                              ;; is its own entry and its value cell is at +16.  Declined, nothing done:
                              ;; non-symbol-object names, uninterned, alias/buffer-local/forwarded/
                              ;; trapped cells, watcher mode, workers, root-pin capture, keywords and
                              ;; legacy view values.  The matching unbind is `wf_bytecode_w_lean_store'.
                              (if (vw-isnt symbol name) 0
                                (if (vw-is view valw) 0
                                  (let* ((hdr (ptr-read-u64 (vw-addr symbol name) 0)))
                                    (if (/= (logand hdr 3903) 4) 0
                                      (if (/= (logand (ptr-read-u64 env 112) 1048576) 0) 0
                                        (if (/= (ptr-read-u64 env 168) 0) 0
                                          (if (/= (ptr-read-u64 (data-addr nl_thread_registry) 0) 0) 0
                                            (if (= (ptr-read-u64 (data-addr nl_root_pin_control) 48) 2) 0
                                              (if (= (let* ((nm (ptr-read-u64 (vw-addr symbol name) 8)))
                                                       (if (vw-is string nm)
                                                           (let* ((sb (vw-addr string nm)) (n0 (ptr-read-u64 sb 8))
                                                                  (n (if (< n0 0)
                                                                         (logand (ptr-read-u64 sb 0) 9223372036854775807)
                                                                       n0)))
                                                             (if (< n 1) 0
                                                               (if (= (ptr-read-u8 (ptr-read-u64 sb 24) 0) 58) 1 0)))
                                                         (bf_keyword_raw name)))
                                                     1)
                                                  0
                                                (let* ((saved0 (ptr-read-u64 (vw-addr symbol name) 16))
                                                       (saved (if (vw-is view saved0) (nl_word_canon saved0) saved0)))
                                                  (if (= saved 0) 0
                                                    (seq
                                                     (if (vw-is heap valw) (wf_dirty) 0)
                                                     (ptr-write-u64 (vw-addr symbol name) 16 valw)
                                                     saved)))))))))))))
                            (defun wf_aot_find_in (v func)
                              ;; No VM arm.  1 + the installed id of FUNC in table vector V, else 0
                              ;; (linear scan of the at most 16 installed object slots).
                              (let* ((p (nl_word_payload v))
                                     (n (- (/ (vector-len v) 2) %HL2%))
                                     (key (vw-ref vectorlike (nl_word_payload func)))
                                     (i 0) (r 0))
                                (seq
                                 (while (if (= r 0) (< i n) 0)
                                   (seq
                                    ;; All admitted table entries are canonical vectorlike words.
                                    ;; Compare the whole word against a canonicalized callee.
                                    (if (= (ptr-read-u64 (+ p 8) (* i 8)) key)
                                        (setq r (+ i 1)) 0)
                                    (setq i (+ i 1))))
                                 r)))
                            (defun wf_aot_tagged (p)
                              ;; Bit 6 of a bytecode header marks an installed AOT object.
                              (/= (logand (ptr-read-u8 p 0) 64) 0))
                            (defun wf_aot_sync (v publish)
                              ;; Tag the installed bytecode words and rebuild the per-id caches.
                              ;; +24 is epoch+1, +96 is table data (entry counters),
                              ;; +208+8i the object word, +336+8i the constants data address.  Lisp objects do not move (the
                              ;; production collector is mark+sweep).
                              (if (= (ptr-read-u64 (data-addr nl_aot_state) 24)
                                     (+ (ptr-read-u64 (data-addr nl_mxcache_epoch) 0) 1))
                                  0
                                (let* ((n (- (/ (vector-len v) 2) %HL2%)) (i 0))
                                  (if (if (/= (nl_vector_slot_word v (+ %L% (* 2 n))) (vw-t)) 1 (> n 16)) 0
                                    (seq
                                     (ptr-write-u64 (data-addr nl_aot_state) 96 (+ (nl_word_payload v) 8))
                                     (ptr-write-u64 (data-addr nl_aot_state) 176 (+ (nl_word_payload v) (+ 8 (* 16 n))))
                                     ;; Lean words 6/7: the captured autoload-do-load object and `autoload',
                                     ;; kept only when both are heap words (else 0: the inline path declines).
                                     (let* ((aw (nl_vector_slot_word v (+ (* 2 n) 6)))
                                            (sw (nl_vector_slot_word v (+ (* 2 n) 7))))
                                       (seq (ptr-write-u64 (data-addr nl_aot_state) 184
                                                           (if (vw-is vectorlike aw) (if (vw-is vectorlike sw) aw 0) 0))
                                            (ptr-write-u64 (data-addr nl_aot_state) 192
                                                           (if (vw-is vectorlike sw) sw 0))))
                                     (setq i 0)
                                     (while (< i n)
                                       (let* ((w (nl_vector_slot_word v i)))
                                         (seq
                                          (if (and (= publish 1) (>= w 4096) (vw-is vectorlike w)
                                                   (= (logand (ptr-read-u8 w (vw-off vectorlike 0 w)) 63) 17))
                                              (ptr-write-u8 w (vw-off vectorlike 0) (logior (ptr-read-u8 w (vw-off vectorlike 0)) 64))
                                            0)
                                          (ptr-write-u64 (data-addr nl_aot_state) (+ %OB% (* i 8))
                                                         (if (vw-is vectorlike w) w 0))
                                          (ptr-write-u64 (data-addr nl_aot_state) (+ %CB% (* i 8))
                                                         (if (vw-is vectorlike w)
                                                             (+ (nl_word_payload
                                                                 (ptr-read-u64 (+ (nl_word_payload w) 16) 16))
                                                                8)
                                                           0))
                                          (setq i (+ i 1)))))
                                     (ptr-write-u64 (data-addr nl_aot_state) 24
                                                    (+ (ptr-read-u64 (data-addr nl_mxcache_epoch) 0) 1))
                                     0)))))
                            (defun wf_aot_gd (fw off)
                              ;; No VM arm; guards the direct native call of an AOT callee.  1 when FW
                              ;; (a constant callee symbol word) currently has as its function cell
                              ;; exactly the installed object cached at state+OFF, so redefinition or
                              ;; advice of the callee falls back to the generic call.
                              (if (vw-is symbol fw)
                                  (if (= (logand (ptr-read-u8 fw (vw-off symbol 0)) 63) 4)
                                      (let* ((slot (ptr-read-u64 fw (vw-off symbol 24))))
                                        (if (= slot 0) 0
                                          (if (= (ptr-read-u64 (data-addr nl_aot_state) 24)
                                                 (+ (ptr-read-u64 (data-addr nl_mxcache_epoch) 0) 1))
                                              (if (= slot (ptr-read-u64 (data-addr nl_aot_state) off)) 1 0)
                                            0)))
                                    0)
                                0))
                            (defun wf_aot_adl (fw a)
                              ;; 1 when the call (autoload-do-load A ...) through the constant callee
                              ;; symbol word FW may answer A directly: FW's function cell is exactly the
                              ;; original autoload-do-load object captured at state+184 (state valid),
                              ;; and A is not a cons whose car is the symbol `autoload' (state+192).
                              ;; Declines (0) on anything else, including an unusual cons shape.
                              (if (vw-is symbol fw)
                                  (if (= (logand (ptr-read-u8 fw (vw-off symbol 0)) 63) 4)
                                      (let* ((slot (ptr-read-u64 fw (vw-off symbol 24))))
                                        (if (= slot 0) 0
                                          (if (= slot (ptr-read-u64 (data-addr nl_aot_state) 184))
                                              (if (= (ptr-read-u64 (data-addr nl_aot_state) 24)
                                                     (+ (ptr-read-u64 (data-addr nl_mxcache_epoch) 0) 1))
                                                  (if (vw-is cons a)
                                                      (if (= (ptr-read-u64 (vw-addr cons a) 0)
                                                             (ptr-read-u64 (data-addr nl_aot_state) 192))
                                                          0 1)
                                                    (if (vw-is immediate a) 1
                                                      (if (vw-is nil a) 1
                                                        ;; A boxed cons (a subr or special form is one, with car
                                                        ;; `builtin') answers 1 unless its car is `autoload', the
                                                        ;; same test as the direct-cons arm above.
                                                        (if (= (wf_bytecode_w_consp a) 1)
                                                            (if (= (nl_cons_car_word a)
                                                                   (ptr-read-u64 (data-addr nl_aot_state) 192))
                                                                0 1)
                                                          1))))
                                                0)
                                            0)))
                                    0)
                                0))
                            (defun wf_aot_xb (nbytes scroff)
                              ;; No VM arm (the VM keeps these on its rooted frame).  Heap block for the
                              ;; view scratch of slow operations: the 128-byte view scratch at SCROFF
                              ;; (first view a valid nil), then a name buffer.  The caller keeps it in a
                              ;; local, so the collector scans it.
                              (let* ((b (alloc-bytes nbytes 8)))
                                (seq (ptr-write-u64 b scroff 0) (ptr-write-u64 b (+ scroff 8) 0)
                                     (ptr-write-u64 b (+ scroff 16) 0) (ptr-write-u64 b (+ scroff 24) 0)
                                     b)))
                            (defun wf_aot_catch (env cnd)
                              ;; Mirrors the condition-case handler resume of `wf_bytecode_execute_frame'
                              ;; (pushconditioncase, raw 49).  The condition object (SIGNAL . DATA) when
                              ;; the stashed signal matches the condition list CND (exit state cleared,
                              ;; as the VM does when it resumes a handler); 0 otherwise.
                              (if (= (ptr-read-u64 268435472 0) 1)
                                  (if (= (wf_bytecode_condition_matches env (nl_exit_tag_w) cnd) 1)
                                      (let* ((c (wf_bytecode_w_cons2 (nl_exit_tag_w) (nl_exit_val_w))))
                                        (seq (ptr-write-u64 268435472 0 0)
                                             (ptr-write-u64 (data-addr nl_bt_snapshot) 0 0)
                                             (atomic-fetch-add 268435544 1)
                                             c))
                                    0)
                                0))
                            (defun wf_aot_try (func mem first argc env)
                              ;; FUNC has the AOT header bit. Worker stacks run the VM.
                              ;; While handlers are armed the VM runs it: AOT code does not
                              ;; record its condition-case clauses.
                              (if (or (/= (ptr-read-u64 (data-addr nl_thread_registry) 0) 0)
                                      (/= (ptr-read-u64 (data-addr nl_sig_armed) 0) 0)) 2
                                (let* ((v (wf_aot_vec env)))
                                  (if (= v 0) 2
                                    (let* ((aid (seq (wf_aot_sync v 0) (wf_aot_find_in v func))))
                                      (if (and (/= aid 0)
                                               (= (ptr-read-u64 (data-addr nl_aot_state) 24)
                                                  (+ (ptr-read-u64 (data-addr nl_mxcache_epoch) 0) 1)))
                                          (wf_aot_call (- aid 1) func mem first argc env)
                                        2))))))
                            (defun wf_aot_lean_call (env xb argc)
                              ;; Stage 4d: cheap native->VM entry for the generic call arm.  XB is the
                              ;; caller's rooted operand block: XB[0] the function word, XB[1..ARGC] the
                              ;; arguments; the value replaces XB[0].  The callee frame is reserved on the
                              ;; root stack (LIFO, released here on every exit) and run by
                              ;; `wf_cb_lean_call', the mapcar callback entry, whose ROOTS layout
                              ;; (+24 result, +32 arguments) XB-24 matches.  0 done, 1 signalled,
                              ;; 2 not handled (nothing ran; the caller takes `wf_bytecode_call').
                              ;; Declines: lean disabled (flag), a worker thread registered, the AOT
                              ;; state not valid, a callee that is not a lexical byte-code closure
                              ;; (redefinition, advice, subr, macro), an AOT-installed callee, a
                              ;; depth outside the VM's range, or any decline of `wf_cb_lean_call'.
                              ;; Counters (lean region at nl_aot_state+176): +0 hits, +8 callee not a
                              ;; bytecode closure, +16 AOT-installed callee, +24 other declines before the
                              ;; reservation, +32 declines in the lean checks, +40 disable flag.
                              (let* ((lc (ptr-read-u64 (data-addr nl_aot_state) 176)))
                                (if (if (= lc 0) 1
                                      (if (/= (ptr-read-u64 lc 40) 1) 1
                                        (if (/= (ptr-read-u64 (data-addr nl_thread_registry) 0) 0) 1
                                          (/= (ptr-read-u64 (data-addr nl_aot_state) 24)
                                              (+ (ptr-read-u64 (data-addr nl_mxcache_epoch) 0) 1)))))
                                    2
                                  (let* ((fw (ptr-read-u64 xb 0))
                                         ;; Cheap pre-filter: a symbol whose function slot is a cons or a
                                         ;; non-closure object (subr, macro, interpreted function) is declined
                                         ;; without the environment lookup.
                                         (skip (if (vw-isnt symbol fw) 0
                                                 (if (/= (logand (ptr-read-u8 fw (vw-off symbol 0)) 63) 4) 0
                                                   (let* ((slot (ptr-read-u64 fw (vw-off symbol 24))))
                                                     (if (vw-is cons slot) 1
                                                       (if (vw-is vectorlike slot)
                                                           (if (< slot 4096) 0
                                                             (if (= (logand (ptr-read-u8 slot (vw-off vectorlike 0 slot)) 63) 17) 0 1))
                                                         0))))))
                                         (target (if (= skip 1) 0 (wf_cb_target env fw))))
                                    (if (if (= target 0) 1 (< (record-slot-count target) 4))
                                        (seq (ptr-write-u64 lc 8 (+ (ptr-read-u64 lc 8) (vw-fixnum-delta 1))) 2)
                                      (let* ((rp (+ (nl_word_payload target) 16))
                                             (dw (ptr-read-u64 rp 0))
                                             (sw (ptr-read-u64 rp 24))
                                             (depth (vw-fixnum-sar sw))
                                             (bad (if (vw-isnt fixnum dw) 1
                                                    (if (vw-isnt fixnum sw) 1
                                                      (if (< depth 0) 1
                                                        (if (> depth 131063) 1 0)))))
                                             (inst (if (= bad 1) 0
                                                     (if (= (wf_aot_tagged (nl_word_payload target)) 0) 0
                                                       (if (/= (wf_aot_find target env) 0) 1 0)))))
                                        (if (= inst 1)
                                            (seq (ptr-write-u64 lc 16 (+ (ptr-read-u64 lc 16) (vw-fixnum-delta 1))) 2)
                                          (if (= bad 1)
                                              (seq (ptr-write-u64 lc 24 (+ (ptr-read-u64 lc 24) (vw-fixnum-delta 1))) 2)
                                            (let* ((mark (nl_root_mark env))
                                                   (cell (nl_root_frame env 4))
                                                   (fp (if (= cell 0) 0 (nl_root_frame env (+ depth 7)))))
                                              (if (if (= fp 0) 1 (/= fp (+ cell 64)))
                                                  (seq (nl_root_release env mark)
                                                       (ptr-write-u64 lc 24 (+ (ptr-read-u64 lc 24) (vw-fixnum-delta 1)))
                                                       2)
                                                (let* ((frame (nl_n4_push_words env fw (+ xb 8) argc))
                                                       (lean (wf_cb_lean_call target (- xb 24) argc env cell)))
                                                  (if (= lean 2)
                                                      (seq (if (= frame 0) 0
                                                             (ptr-write-u64 (ptr-read-u64 env 176) 0
                                                                            (- (ptr-read-u64 (ptr-read-u64 env 176) 0) 1)))
                                                           (nl_root_release env mark)
                                                           (ptr-write-u64 lc 32 (+ (ptr-read-u64 lc 32) (vw-fixnum-delta 1)))
                                                           2)
                                                    (let* ((r (if (= (nl_n4_finish_w (if (= lean 0) (ptr-read-u64 xb 0) (vw-exit))
                                                                                     env 0 frame) (vw-exit))
                                                                  1 0)))
                                                      (seq (nl_root_release env mark)
                                                           (ptr-write-u64 lc 0 (+ (ptr-read-u64 lc 0) (vw-fixnum-delta 1)))
                                                           r))))))))))))))
                            (defun wf_aot_nreverse (head)
                              ;; The VM fast loop's nreverse arm (stage 2a, raw 159) on a word: the
                              ;; reversed head, or 0 (nothing written) for a dotted, circular, long or
                              ;; non-list operand.  No allocation, no scratch.
                              (if (vw-is nil head) (vw-nil)
                                (if (vw-isnt cons head) 0
                                  (let* ((p head) (prev (vw-nil)) (nx 0) (n 0) (st 0))
                                    (seq
                                     (while (= st 0)
                                       (seq (setq nx (ptr-read-u64 (vw-addr cons p) 8))
                                            (if (vw-is cons nx)
                                                (seq (setq p nx) (setq n (+ n 1))
                                                     (if (> n 4096) (setq st 2) 0))
                                              (setq st (if (vw-is nil nx) 1 2)))))
                                     (if (= st 1)
                                         (seq (wf_dirty)
                                              (setq p head)
                                              (while (vw-isnt nil p)
                                                (seq (setq nx (ptr-read-u64 (vw-addr cons p) 8))
                                                     (ptr-write-u64 (vw-addr cons p) 8 prev)
                                                     (setq prev p)
                                                     (setq p nx)))
                                              prev)
                                       0))))))
                            (defun wf_aot_nconc2 (nfirst nsecond)
                              ;; The VM fast loop's nconc arm (stage 2a, raw 164): the result word, or 0
                              ;; (nothing written) when the operands are not the simple case.
                              (if (vw-is nil nfirst) nsecond
                                (if (if (vw-is cons nfirst) (vw-isnt view nsecond) 0)
                                    (let* ((tail nfirst) (nx 0) (n 0) (st 0))
                                      (seq
                                       (while (= st 0)
                                         (seq (setq nx (ptr-read-u64 (vw-addr cons tail) 8))
                                              (if (vw-is cons nx)
                                                  (seq (setq tail nx) (setq n (+ n 1))
                                                       (if (> n 4096) (setq st 2) 0))
                                                (setq st (if (vw-is view nx) 2 1)))))
                                       (if (= st 1)
                                           (seq (wf_dirty) (ptr-write-u64 (vw-addr cons tail) 8 nsecond) nfirst)
                                         0)))
                                  0)))
                            (defun wf_aot_symfn (env sa)
                              ;; The VM fast loop's symbol-function arm (raw 75): the function word, or 0
                              ;; (decline, nothing done).
                              (if (vw-is symbol sa)
                                  (if (/= (wf_bytecode_w_symobj_p sa) 0)
                                      (let* ((fv (nelisp_env_lookup_function_w (+ env 0) (+ env 64) sa 0)))
                                        (if (= fv (vw-exit)) (vw-exit)
                                          (if (= fv (vw-decline)) (vw-nil) (if (= (nl_word_tag64 fv) 0) (vw-nil) fv))))
                                    0)
                                0))
                            (defun wf_aot_assq (a b)
                              ;; The VM fast loop's assq arm (raw 158), bounded to 64 elements: the
                              ;; matching pair or nil, or 0 (decline) for anything it does not take.
                              (if (= (wf_bytecode_w_tag a) 19) 0
                                (let* ((ref 64) (word 0) (cur b))
                                  (seq
                                   (while (if (= word 0) (if (> ref 0) (= (wf_bytecode_w_consp cur) 1) 0) 0)
                                     (let* ((el (nl_cons_car_word cur)))
                                       (seq
                                        (if (= (wf_bytecode_w_consp el) 1)
                                            (if (= (wf_bytecode_w_tag (nl_cons_car_word el)) 19) (setq word -1)
                                              (if (= (wf_bytecode_w_eqw a (nl_cons_car_word el)) 1) (setq word el) 0))
                                          0)
                                        (if (= word 0) (seq (setq cur (nl_cons_cdr_word cur)) (setq ref (- ref 1))) 0))))
                                   (if (= word -1) 0
                                     (if (/= word 0) word
                                       (if (= (wf_bytecode_w_nilp cur) 1) (vw-nil) 0)))))))
                            (defun wf_aot_switch_sym (a b codelen)
                              ;; Fast path of `wf_aot_switch' for the common shape: a symbol-object key
                              ;; and a direct eq/eql hash table whose identity index is current.  Same
                              ;; probe as `wf_bytecode_switch_find' with every check fused and no
                              ;; nested calls except the symbol hash; -4 when any precondition fails
                              ;; (the caller then takes the general path), else the arm's answer.
                              (if (if (vw-is symbol a) (= (logand (ptr-read-u64 (vw-addr symbol a) 0) 63) 4) 0)
                                  (if (if (vw-is vectorlike b) (= (logand (ptr-read-u64 (vw-addr vectorlike b) 0) 63) 22) 0)
                                      (let* ((fm (ptr-read-u64 (vw-addr vectorlike b) 8)))
                                        (if (vw-is vectorlike fm)
                                            (let* ((fh (vw-addr vectorlike fm)) (fc (vw-fixnum-sar (ptr-read-u64 fh 48))))
                                              (if (if (>= (sar (ptr-read-u64 fh 0) 8) 15)
                                                      (if (if (= fc -102) 1 (= fc -103))
                                                          (if (= (vw-fixnum-sar (ptr-read-u64 fh 56)) (ptr-read-u64 268436376 0))
                                                              (= (vw-fixnum-sar (ptr-read-u64 fh 64)) fh)
                                                            0)
                                                        0)
                                                    0)
                                                  (let* ((mb (+ fm (vw-off vectorlike 8)))
                                                         (pairs (ptr-read-u64 mb 88))
                                                         (index (ptr-read-u64 (vw-addr vectorlike b) 16)))
                                                    (if (if (vw-is vectorlike pairs) (vw-is vectorlike index) 0)
                                                        (let* ((pb (+ pairs (vw-off vectorlike 8))) (ib (+ index (vw-off vectorlike 8)))
                                                               (hash (logand (nl_ht_symbol_hash a) 1073741823))
                                                               (i (vw-fixnum-sar (ptr-read-u64 ib (* 8 (nl_ht_hash_index hash (sar (ptr-read-u64 (- ib 8) 0) 8))))))
                                                               (nb 0) (entry 0) (bad 0))
                                                          (seq
                                                           (while (if (>= i 0) (if (= entry 0) (= bad 0) 0) 0)
                                                             (let ((other (ptr-read-u64 pb (* 16 i))))
                                                               (if (= a other) (setq entry (+ i 1))
                                                                 (if (= (nl_so_p other) 1)
                                                                     (seq
                                                                      (if (= nb 0)
                                                                          (let* ((nw (ptr-read-u64 mb 112)))
                                                                            (if (vw-is vectorlike nw) (setq nb (+ nw (vw-off vectorlike 8))) (setq bad 1)))
                                                                        0)
                                                                      (if (= bad 0) (setq i (vw-fixnum-sar (ptr-read-u64 nb (* 8 i)))) 0))
                                                                   (setq bad 1)))))
                                                           (if (= bad 1) -4
                                                             (if (= entry 0) -1
                                                               (let* ((word (ptr-read-u64 pb (+ (* 16 (- entry 1)) 8))))
                                                                 (if (vw-is fixnum word)
                                                                     (let* ((off (vw-fixnum-sar word)))
                                                                       (if (if (< off 0) 1 (>= off codelen)) -3 off))
                                                                   -3))))))
                                                      -4))
                                                -4))
                                          -4))
                                    -4)
                                -4))
                            (defun wf_aot_switch (a b codelen)
                              ;; The VM fast loop's switch arm (raw 183) on words, no view scratch: the
                              ;; absolute target offset, -1 for a miss, -3 when this arm declines (the
                              ;; caller then takes `wf_bytecode_switch').
                              (let* ((fr (wf_aot_switch_sym a b codelen)))
                                (if (/= fr -4) fr
                                  (if (if (= (wf_bytecode_w_tag a) 19) 1 (= (logand b 1) 1)) -3
                                    (if (/= (bf_hash_table_p_raw b) 1) -3
                                      (let* ((mode (nl_ht_test_mode b)))
                                        (if (if (= mode 1) 0 (/= mode 2)) -3
                                          (let* ((ref (wf_bytecode_switch_find b a mode)))
                                            (if (<= ref 0) -1
                                              (let* ((word (nl_ht_entry_value b ref)))
                                                (if (/= (wf_bytecode_w_tag word) 2) -3
                                                  (let* ((off (wf_bytecode_w_int word)))
                                                    (if (if (< off 0) 1 (>= off codelen)) -3 off)))))))))))))
                            (defun wf_aot_find (func env)
                              ;; No VM arm.  1 + the installed id of the callee word FUNC, else 0; used
                              ;; by the VM call arms to decline the lean entry for AOT-installed targets.
                              (let* ((v (wf_aot_vec env)))
                                (if (= v 0) 0
                                  (seq (wf_aot_sync v 0)
                                       (wf_aot_find_in v func)))))
                            ))
     (nelisp-aot--leaf-helpers)
     ;; Profiling counter helper: emitted only by an NELISP_AOT_PROF=1 build, so
     ;; the default image carries no profiling code.
     (when nelisp-aot--prof
       '((defun wf_aot_prof (i)
           ;; Count one execution of profiled site I (words from lean region +64).
           (let* ((lc (ptr-read-u64 (data-addr nl_aot_state) 176)))
             (if (= lc 0) 0
               (ptr-write-u64 lc (+ 64 (* i 8)) (+ (ptr-read-u64 lc (+ 64 (* i 8))) (vw-fixnum-delta 1))))))))
     ;; The generated call chain: `wf_aot_call' dispatches on the install id to the
     ;; per-id entry wrapper `wf_aot_ent_ID', which loads the (at most 5) argument
     ;; words from the VM argument memory (missing optionals are nil, word 3) and
     ;; calls the translated body `wf_aot_ID'.  Unknown ids answer 2 (not handled).
     (list
      (let ((chain 2))
        (dotimes (j k)
          (setq chain `(if (= id ,(- k 1 j)) (,(intern (format "wf_aot_ent_%d" (- k 1 j)))
                                              mem first argc env)
                         ,chain)))
        `(defun wf_aot_call (id func mem first argc env) ,chain)))
     (mapcar (lambda (row)
               (let* ((id (nth 0 row)) (tm (aref (nth 3 row) 0)) (nargs (ash tm -8))
                      (rest-p (/= (logand tm 128) 0))
                      (call `(,(intern (format "wf_aot_%d" id)) env
                              ,@(mapcar (lambda (j) `(if (< ,j argc) (ptr-read-u64 mem (* (+ first ,j) 8)) (vw-nil)))
                                        (number-sequence 0 (1- nargs)))
                              ,@(and rest-p '(rl)))))
                 `(defun ,(intern (format "wf_aot_ent_%d" id)) (mem first argc env)
                    ,(if rest-p
                         ;; The rest list is consed from the last argument down; RL and I are native
                         ;; locals, which the collector scans conservatively on the main thread.
                         `(let* ((rl (vw-nil)) (i (- argc 1)))
                            (seq (while (>= i ,nargs)
                                   (seq (setq rl (wf_bytecode_w_cons2 (ptr-read-u64 mem (* (+ first i) 8)) rl))
                                        (setq i (- i 1))))
                                 ,call))
                       call))))
             rows)
     (mapcar (lambda (row) (nth 4 row)) rows))))

(provide 'nelisp-aot-bytecode)
;;; nelisp-aot-bytecode.el ends here
