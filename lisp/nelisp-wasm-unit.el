;;; nelisp-wasm-unit.el --- Runtime units as one wasm module -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Doc 192 §9.  The standalone runtime is written in the AOT compiler's
;; raw language and compiled for each native target by an emitter over one
;; IR.  This file is that emitter for wasm32, plus the linker that turns
;; the functions and data sections of all units into one module.  The IR
;; is the linux-x86_64 program's: the same source, the same inlining, the
;; same Linux system call numbers.  Only instruction selection differs.
;;
;; A machine word is an i64.  Addresses are i64 values below 4 GiB and are
;; wrapped at each access.  A function's parameters and `let' slots are
;; wasm locals.  The collector scans the machine stack conservatively, so
;; a function that can reach a collection also has a frame in linear
;; memory, on a stack that the global SP points into; there it keeps a
;; copy of every slot and of each operand that waits for a later operand.
;; `frame-alloc' blocks live in the same frame.
;;
;; A function pointer is BASE + 16 * TABLE-INDEX, BASE beyond 4 GiB: not
;; zero, 16-aligned, and never an address of linear memory.  All table
;; entries have one type; an entry is a thunk that drops what its function
;; does not take, because native callers may pass more.

;;; Code:

(require 'cl-lib)
(require 'nelisp-aot-compiler)

(define-error 'nelisp-wasm-unit-error "Cannot compile a runtime unit to wasm")

(defconst nelisp-wasm-unit-function-base #x700000000
  "Added to 16 times a table index to make a function pointer.")
(defconst nelisp-wasm-unit-stack-bottom #x10000)
(defconst nelisp-wasm-unit-stack-top #x4000000
  "The memory stack grows down from here; static data starts here.")

(defvar nelisp-wasm-unit--functions nil "Hash: name symbol -> index.")
(defvar nelisp-wasm-unit--arities nil "Hash: name symbol -> parameter count.")
(defvar nelisp-wasm-unit--collecting nil
  "Hash: name symbol -> t when a call may reach the collector.")
(defvar nelisp-wasm-unit--table nil "Hash: name symbol -> table index.")
(defvar nelisp-wasm-unit--table-names nil "Table entries, newest first.")
(defvar nelisp-wasm-unit--table-arity 0)
(defvar nelisp-wasm-unit--data nil "Hash: data symbol -> address.")
(defvar nelisp-wasm-unit--literals nil "Hash: byte list -> address.")
(defvar nelisp-wasm-unit--literal-chunks nil)
(defvar nelisp-wasm-unit--literal-end 0)
(defvar nelisp-wasm-unit--missing nil "Hash: undefined function -> stub number.")
(defvar nelisp-wasm-unit--warnings nil)

;; One function's state.
(defvar nelisp-wasm-unit--name nil)
(defvar nelisp-wasm-unit--locals nil "Hash: slot -> local index.")
(defvar nelisp-wasm-unit--next-local 0)
(defvar nelisp-wasm-unit--free-temps nil)
(defvar nelisp-wasm-unit--roots nil "Non-nil when slots are copied to the frame.")
(defvar nelisp-wasm-unit--frame-local nil)
(defvar nelisp-wasm-unit--spill-base 0)
(defvar nelisp-wasm-unit--spill-depth 0)
(defvar nelisp-wasm-unit--spill-max 0)
(defvar nelisp-wasm-unit--depth 0 "Open wasm blocks.")
(defvar nelisp-wasm-unit--loop nil "Depth of the self-tail-call loop, or nil.")
(defvar nelisp-wasm-unit--params 0)
(defvar nelisp-wasm-unit--collects nil "Hash: IR node -> yes or no.")

(defsubst nelisp-wasm-unit--get (node key)
  (nelisp-aot-compiler--ir-get node key))
(defsubst nelisp-wasm-unit--kind (node) (aref node 0))

(defun nelisp-wasm-unit--symbol (name)
  (if (symbolp name) name (intern name)))

;;; Bytes, into the current unibyte buffer

(defsubst nelisp-wasm-unit--byte (n) (insert-byte n 1))

(defun nelisp-wasm-unit--u (n)
  "Insert N as an unsigned LEB128."
  (while (> n 127)
    (insert-byte (logior 128 (logand n 127)) 1)
    (setq n (ash n -7)))
  (insert-byte n 1))

(defun nelisp-wasm-unit--s (n)
  "Insert N as a signed LEB128."
  (while (not (<= -64 n 63))
    (insert-byte (logior 128 (logand n 127)) 1)
    (setq n (ash n -7)))
  (insert-byte (logand n 127) 1))

(defun nelisp-wasm-unit--const (n)
  "Insert an i64.const of N, taken modulo 2^64."
  (setq n (logand n #xffffffffffffffff))
  (when (>= n #x8000000000000000) (setq n (- n #x10000000000000000)))
  (nelisp-wasm-unit--byte #x42)
  (nelisp-wasm-unit--s n))

(defsubst nelisp-wasm-unit--local-get (i)
  (nelisp-wasm-unit--byte #x20) (nelisp-wasm-unit--u i))
(defsubst nelisp-wasm-unit--local-set (i)
  (nelisp-wasm-unit--byte #x21) (nelisp-wasm-unit--u i))
(defsubst nelisp-wasm-unit--local-tee (i)
  (nelisp-wasm-unit--byte #x22) (nelisp-wasm-unit--u i))

(defun nelisp-wasm-unit--open (opcode type)
  "Open a block, loop or if of TYPE: `value', `test' or nil."
  (nelisp-wasm-unit--byte opcode)
  (nelisp-wasm-unit--byte (pcase type ('value #x7e) ('test #x7f) (_ #x40)))
  (setq nelisp-wasm-unit--depth (1+ nelisp-wasm-unit--depth)))

(defun nelisp-wasm-unit--close ()
  (nelisp-wasm-unit--byte #x0b)
  (setq nelisp-wasm-unit--depth (1- nelisp-wasm-unit--depth)))

(defun nelisp-wasm-unit--temp ()
  "Return a scratch local."
  (or (pop nelisp-wasm-unit--free-temps)
      (prog1 nelisp-wasm-unit--next-local
        (setq nelisp-wasm-unit--next-local (1+ nelisp-wasm-unit--next-local)))))

(defun nelisp-wasm-unit--release (temp) (push temp nelisp-wasm-unit--free-temps))

(defun nelisp-wasm-unit--local (slot)
  "Return the wasm local of frame SLOT."
  (or (gethash slot nelisp-wasm-unit--locals)
      (puthash slot (nelisp-wasm-unit--temp) nelisp-wasm-unit--locals)))

;;; Which code can reach a collection

(defconst nelisp-wasm-unit--helpers
  '((alloc-bytes nl_alloc_bytes :size :align)
    (dealloc-bytes nl_dealloc_bytes :ptr :size :align)
    (record-slot-count nlw_op_vectorlike_length :ptr)
    (vector-len nlw_op_vectorlike_length :ptr)
    (sexp-tag nlw_op_sexp_tag :ptr)
    (sexp-int-make nlw_op_int_make :slot :val)
    (sexp-int-unwrap nlw_op_int_unwrap :ptr)
    (sexp-float-unwrap nlw_op_float_unwrap :ptr)
    (sexp-write-nil nlw_op_write_nil :slot)
    (sexp-write-t nlw_op_write_t :slot)
    (sexp-write-str nl_alloc_str :bytes-ptr :len :slot)
    (sexp-write-symbol nl_alloc_symbol :bytes-ptr :len :slot)
    (cons-null-p nlw_op_cons_null_p :ptr)
    (cons-car nlw_op_cons_car :ptr :slot)
    (cons-cdr nlw_op_cons_cdr :ptr :slot)
    (cons-make nlw_op_cons_make :car-ptr :cdr-ptr :slot)
    (cons-make-with-clone nlw_op_cons_make :car-ptr :cdr-ptr :slot)
    (cons-set-car nlw_op_cons_set_car :handle :val-ptr)
    (cons-set-cdr nlw_op_cons_set_cdr :handle :val-ptr)
    (sexp-payload-ptr nlw_op_cons_payload_or_0 :ptr)
    (sexp-payload-ptr-record nlw_op_record_payload_or_0 :ptr)
    (record-make nlw_op_record_make :tag-ptr :slot-count :slot)
    (record-type-tag nl_record_type_copy :ptr :slot)
    (record-slot-ref-ptr nl_record_slot_ptr :ptr :idx)
    (record-slot-ref nlw_op_record_slot_ref :ptr :idx :slot)
    (record-slot-set nlw_op_record_slot_set :ptr :idx :val-ptr)
    (vector-make nlw_op_vector_make :cap :slot)
    (vector-ref-ptr nl_vector_slot_ptr :ptr :idx)
    (vector-ref nlw_op_vector_slot_ref :ptr :idx :slot)
    (vector-slot-set nlw_op_vector_slot_set :ptr :idx :val-ptr)
    (cell-make nlw_op_cell_make :val-ptr :slot)
    (cell-value nlw_op_cell_value :ptr :slot)
    (cell-set-value nlw_op_cell_set_value :ptr :val-ptr)
    (cell-null-p nlw_op_cell_null_p :ptr)
    (str-len nlw_op_str_len :ptr)
    (str-bytes-ptr nl_str_bytes_ptr :ptr)
    (str-eq nlw_op_str_eq :a :b)
    (symbol-eq nlw_op_symbol_eq :a :b)
    (str-char-count nl_str_char_count :ptr)
    (str-codepoint-at nl_str_codepoint_at :ptr :idx :cp-slot :width-slot)
    (str-is-alphanumeric-at nl_str_is_alphanumeric_at :ptr :idx)
    (mut-str-make-empty nl_alloc_mut_str :cap :slot)
    (mut-str-push-byte nlw_op_mut_str_push_byte :ptr :byte)
    (mut-str-push-codepoint nlw_op_mut_str_push_codepoint :ptr :codepoint)
    (mut-str-len nl_mut_str_len :ptr)
    (mut-str-finalize nl_mut_str_finalize :ptr :slot))
  "IR operations that are a call: KIND FUNCTION ARGUMENT-KEY...
The `nlw_op_' functions are `nelisp-wasm-unit-operations'.")

(defconst nelisp-wasm-unit--literal-helpers
  '((sexp-write-symbol-lit nl_alloc_symbol :slot last)
    (sexp-write-str-lit nl_alloc_str :slot last)
    (symbol-name-eq nlw_op_symbol_name_eq :ptr first)
    (sexp-name-eq nlw_op_sexp_name_eq :ptr first))
  "Operations with a literal, passed as an address and a length.")

(defun nelisp-wasm-unit--node-function (node)
  "Return the function NODE calls, `pointer' for a computed one, or nil."
  (let ((kind (nelisp-wasm-unit--kind node)))
    (cond
     ((memq kind '(call extern-call))
      (if (nelisp-wasm-unit--get node :fn-value) 'pointer
        (nelisp-wasm-unit--symbol (nelisp-wasm-unit--get node :name))))
     ((cadr (assq kind nelisp-wasm-unit--helpers)))
     ((cadr (assq kind nelisp-wasm-unit--literal-helpers)))
     ((eq kind 'cons-cdr-raw) 'nlw_op_cons_next)
     ((eq kind 'sexp-write-float) 'nl_sexp_write_float))))

(defun nelisp-wasm-unit--callees (defun-ir)
  "Return the names DEFUN-IR calls, with `pointer' for computed calls."
  (let ((seen (make-hash-table :test 'eq)) names)
    (nelisp-aot-compiler--walk-ir
     defun-ir
     (lambda (node)
       (let ((name (nelisp-wasm-unit--node-function node)))
         (when (and name (not (gethash name seen)))
           (puthash name t seen)
           (push name names)))))
    names))

(defun nelisp-wasm-unit--find-collecting (defuns)
  "Fill `nelisp-wasm-unit--collecting' for DEFUNS."
  (let ((callers (make-hash-table :test 'eq))
        (queue (list 'pointer 'nl_gc_scan_regs)))
    (dolist (d defuns)
      (let ((name (nelisp-wasm-unit--symbol (nelisp-wasm-unit--get d :name))))
        (dolist (callee (nelisp-wasm-unit--callees d))
          (push name (gethash callee callers)))))
    (dolist (name queue) (puthash name t nelisp-wasm-unit--collecting))
    (while queue
      (dolist (caller (gethash (pop queue) callers))
        (unless (gethash caller nelisp-wasm-unit--collecting)
          (puthash caller t nelisp-wasm-unit--collecting)
          (push caller queue))))))

(defun nelisp-wasm-unit--collects-p (node)
  "Return non-nil when evaluating NODE may collect."
  (cond
   ((nelisp-aot-compiler--ir-node-p node)
    (pcase (nelisp-wasm-unit--kind node)
      ((or 'imm 'ref 'data-addr 'addr-of 'frame-alloc) nil)
      (_
       (let ((known (gethash node nelisp-wasm-unit--collects)))
         (eq 'yes
             (or known
                 (puthash
                  node
                  (if (or (let ((name (nelisp-wasm-unit--node-function node)))
                            (and name (gethash name nelisp-wasm-unit--collecting)))
                          (let ((i 1) (n (length node)) found)
                            (while (and (< i n) (not found))
                              (setq found (nelisp-wasm-unit--collects-p (aref node i))
                                    i (1+ i)))
                            found))
                      'yes 'no)
                  nelisp-wasm-unit--collects)))))))
   ((consp node)
    (let (found)
      (while (and (consp node) (not found))
        (setq found (nelisp-wasm-unit--collects-p (pop node))))
      (or found (and node (nelisp-wasm-unit--collects-p node)))))))

(defun nelisp-wasm-unit--plain-p (node)
  "Return non-nil when NODE's value can't be a heap address."
  (memq (nelisp-wasm-unit--kind node)
        '(imm cmp f64-cmp data-addr addr-of frame-alloc
              ptr-read-u8 ptr-read-u16 ptr-read-u32 f64-bits f64-to-i64-trunc
              ptr-write-u8 ptr-write-u16 ptr-write-u32 ptr-write-u64 while)))

;;; Values

(defun nelisp-wasm-unit--store-root (offset local)
  "Store LOCAL into the frame at byte OFFSET."
  (nelisp-wasm-unit--local-get nelisp-wasm-unit--frame-local)
  (nelisp-wasm-unit--byte #xa7)
  (nelisp-wasm-unit--local-get local)
  (nelisp-wasm-unit--byte #x37) (nelisp-wasm-unit--byte 3)
  (nelisp-wasm-unit--u offset))

(defun nelisp-wasm-unit--operands (nodes &optional emitters)
  "Emit the values NODES in order.
A value that waits while a later one may collect is kept in the frame.
EMITTERS, if given, are the functions that emit each node."
  (let ((rest nodes) (saved nelisp-wasm-unit--spill-depth))
    (while rest
      (let ((node (pop rest)))
        (funcall (or (pop emitters) #'nelisp-wasm-unit--value) node)
        (when (and rest nelisp-wasm-unit--roots
                   (not (memq (nelisp-wasm-unit--kind node) '(ref f64-binop bits-to-f64 i64-to-f64)))
                   (not (nelisp-wasm-unit--plain-p node))
                   (nelisp-wasm-unit--collects-p rest))
          (let ((temp (nelisp-wasm-unit--temp)))
            (nelisp-wasm-unit--local-tee temp)
            (nelisp-wasm-unit--store-root
             (+ nelisp-wasm-unit--spill-base (* 8 nelisp-wasm-unit--spill-depth)) temp)
            (nelisp-wasm-unit--release temp)
            (setq nelisp-wasm-unit--spill-depth (1+ nelisp-wasm-unit--spill-depth)
                  nelisp-wasm-unit--spill-max
                  (max nelisp-wasm-unit--spill-max nelisp-wasm-unit--spill-depth))))))
    (setq nelisp-wasm-unit--spill-depth saved)))

(defun nelisp-wasm-unit--literal (bytes)
  "Return the address of a static copy of the list BYTES."
  (or (gethash bytes nelisp-wasm-unit--literals)
      (let ((address nelisp-wasm-unit--literal-end)
            (text (concat (apply #'unibyte-string bytes) "\0")))
        (push text nelisp-wasm-unit--literal-chunks)
        (setq nelisp-wasm-unit--literal-end (+ address (length text)))
        (puthash bytes address nelisp-wasm-unit--literals))))

(defun nelisp-wasm-unit--function-index (name)
  "Return the index of function NAME, making a trapping stub if undefined."
  (or (gethash name nelisp-wasm-unit--functions)
      (gethash name nelisp-wasm-unit--missing)
      (signal 'nelisp-wasm-unit-error (list :undefined name))))

(defun nelisp-wasm-unit--call (name count)
  "Call NAME, whose COUNT arguments are on the stack."
  (let ((arity (gethash name nelisp-wasm-unit--arities)))
    (when (and arity (/= arity count))
      (push (list :arity nelisp-wasm-unit--name name count arity)
            nelisp-wasm-unit--warnings)
      (while (< count arity) (nelisp-wasm-unit--const 0) (setq count (1+ count)))
      (while (> count arity) (nelisp-wasm-unit--byte #x1a) (setq count (1- count))))
    (nelisp-wasm-unit--byte #x10)
    (nelisp-wasm-unit--u (nelisp-wasm-unit--function-index name))))

(defun nelisp-wasm-unit--pointer (name)
  "Return the function pointer of NAME."
  (+ nelisp-wasm-unit-function-base
     (* 16 (or (gethash name nelisp-wasm-unit--table)
               (let ((index (1+ (length nelisp-wasm-unit--table-names))))
                 (push name nelisp-wasm-unit--table-names)
                 (puthash name index nelisp-wasm-unit--table))))))

(defun nelisp-wasm-unit--data-address (name)
  "Return the address of the data, or the pointer to the function, NAME."
  (setq name (nelisp-wasm-unit--symbol name))
  (or (gethash name nelisp-wasm-unit--data)
      (and (gethash name nelisp-wasm-unit--functions)
           (nelisp-wasm-unit--pointer name))
      (signal 'nelisp-wasm-unit-error
              (list :undefined-data nelisp-wasm-unit--name name))))

(defun nelisp-wasm-unit--split-constant (node)
  "Return (BASE . N) when NODE is BASE + N; BASE is nil for a constant."
  (pcase (nelisp-wasm-unit--kind node)
    ('imm (cons nil (nelisp-wasm-unit--get node :value)))
    ('data-addr (cons nil (nelisp-wasm-unit--data-address (nelisp-wasm-unit--get node :name))))
    ('arith
     (let ((op (nelisp-wasm-unit--get node :op))
           (a (nelisp-wasm-unit--get node :a))
           (b (nelisp-wasm-unit--get node :b)))
       (cond
        ((and (memq op '(+ -)) (eq (nelisp-wasm-unit--kind b) 'imm))
         (let ((split (nelisp-wasm-unit--split-constant a))
               (n (nelisp-wasm-unit--get b :value)))
           (cons (car split) (if (eq op '+) (+ (cdr split) n) (- (cdr split) n)))))
        ((and (eq op '+) (eq (nelisp-wasm-unit--kind a) 'imm))
         (let ((split (nelisp-wasm-unit--split-constant b)))
           (cons (car split) (+ (cdr split) (nelisp-wasm-unit--get a :value)))))
        (t (cons node 0)))))
    (_ (cons node 0))))

(defun nelisp-wasm-unit--memory (ptr offset values emit)
  "Emit the address PTR + OFFSET, then VALUES, then EMIT with a static offset."
  (let* ((p (nelisp-wasm-unit--split-constant ptr))
         (o (nelisp-wasm-unit--split-constant offset))
         (n (+ (cdr p) (cdr o)))
         (bases (delq nil (list (car p) (car o))))
         (static (if (<= 0 n #x7fffffff) n 0))
         (count (length bases))
         (address
          (lambda (node)
            ;; Called for the last base: finish the i32 address.
            (nelisp-wasm-unit--value node)
            (when (= count 2) (nelisp-wasm-unit--byte #x7c))
            (when (zerop static)
              (unless (zerop n)
                (nelisp-wasm-unit--const n) (nelisp-wasm-unit--byte #x7c)))
            (nelisp-wasm-unit--byte #xa7))))
    (if (null bases)
        (progn
          (nelisp-wasm-unit--byte #x41) (nelisp-wasm-unit--byte 0)
          (setq static (logand n #xffffffff))
          (nelisp-wasm-unit--operands values))
      (if (and nelisp-wasm-unit--roots
               (nelisp-wasm-unit--collects-p (append (cdr bases) values)))
          ;; Finish the values first: the base must stay visible meanwhile.
          (let ((temps (mapcar (lambda (_) (nelisp-wasm-unit--temp))
                               (append bases values))))
            (nelisp-wasm-unit--operands (append bases values))
            (dolist (temp (reverse temps)) (nelisp-wasm-unit--local-set temp))
            (nelisp-wasm-unit--local-get (car temps))
            (when (= count 2)
              (nelisp-wasm-unit--local-get (nth 1 temps))
              (nelisp-wasm-unit--byte #x7c))
            (when (and (zerop static) (not (zerop n)))
              (nelisp-wasm-unit--const n) (nelisp-wasm-unit--byte #x7c))
            (nelisp-wasm-unit--byte #xa7)
            (dolist (temp (nthcdr count temps)) (nelisp-wasm-unit--local-get temp))
            (dolist (temp temps) (nelisp-wasm-unit--release temp)))
        (nelisp-wasm-unit--operands
         (append bases values)
         (append (make-list (1- count) #'nelisp-wasm-unit--value) (list address)))))
    (funcall emit static)))

(defun nelisp-wasm-unit--access (opcode align)
  "Return a function emitting memory OPCODE with ALIGN at a static offset."
  (lambda (offset)
    (nelisp-wasm-unit--byte opcode)
    (nelisp-wasm-unit--byte align)
    (nelisp-wasm-unit--u offset)))

(defun nelisp-wasm-unit--f64 (node)
  "Emit NODE, an f64 value."
  (pcase (nelisp-wasm-unit--kind node)
    ('bits-to-f64
     (nelisp-wasm-unit--value (nelisp-wasm-unit--get node :int-expr))
     (nelisp-wasm-unit--byte #xbf))
    ('i64-to-f64
     (nelisp-wasm-unit--value (nelisp-wasm-unit--get node :int-expr))
     (nelisp-wasm-unit--byte #xb9))
    ('imm
     (nelisp-wasm-unit--const
      (nelisp-aot-compiler--f64-imm-bits (nelisp-wasm-unit--get node :value)))
     (nelisp-wasm-unit--byte #xbf))
    ('f64-binop
     (nelisp-wasm-unit--f64 (nelisp-wasm-unit--get node :a))
     (nelisp-wasm-unit--f64 (nelisp-wasm-unit--get node :b))
     (nelisp-wasm-unit--byte
      (pcase (nelisp-wasm-unit--get node :op)
        ('f64-add #xa0) ('f64-sub #xa1) ('f64-mul #xa2) ('f64-div #xa3)
        (op (signal 'nelisp-wasm-unit-error (list :f64-binop op))))))
    ('f64-call
     (nelisp-wasm-unit--f64 (nelisp-wasm-unit--get node :arg))
     (nelisp-wasm-unit--byte
      (pcase (nelisp-wasm-unit--get node :name)
        ('fabs #x99) ('ceil #x9b) ('floor #x9c) ('trunc #x9d) ('nearbyint #x9e)
        ('sqrt #x9f)
        (name (signal 'nelisp-wasm-unit-error (list :f64-call name))))))
    ;; An f64 result travels as its bits, like an f64 argument.
    ((and (or 'extern-call 'call)
          (guard (eq (nelisp-wasm-unit--get node :ret-class) 'f64)))
     (nelisp-wasm-unit--value node)
     (nelisp-wasm-unit--byte #xbf))
    (kind (signal 'nelisp-wasm-unit-error
                  (list :f64 nelisp-wasm-unit--name kind)))))

(defun nelisp-wasm-unit--set-slot (slot value)
  "Emit VALUE into SLOT, and its copy in the frame."
  (nelisp-wasm-unit--value value)
  (let ((local (nelisp-wasm-unit--local slot)))
    (nelisp-wasm-unit--local-set local)
    (when (and nelisp-wasm-unit--roots (not (nelisp-wasm-unit--plain-p value)))
      (nelisp-wasm-unit--store-root (* 8 slot) local))))

(defun nelisp-wasm-unit--test-op (node)
  "Emit NODE as an i32 truth value if it has a direct form, else return nil."
  (pcase (nelisp-wasm-unit--kind node)
    ('cmp
     (let ((op (nelisp-wasm-unit--get node :op))
           (a (nelisp-wasm-unit--get node :a))
           (b (nelisp-wasm-unit--get node :b)))
       (if (and (eq op '=) (eq (nelisp-wasm-unit--kind b) 'imm)
                (eql 0 (nelisp-wasm-unit--get b :value)))
           (progn (nelisp-wasm-unit--value a) (nelisp-wasm-unit--byte #x50))
         (nelisp-wasm-unit--operands (list a b))
         (nelisp-wasm-unit--byte
          (pcase op ('= #x51) ('/= #x52) ('< #x53) ('> #x55) ('<= #x57) ('>= #x59)
                 (_ (signal 'nelisp-wasm-unit-error (list :cmp op)))))))
     t)
    ('f64-cmp
     (let ((op (nelisp-wasm-unit--get node :op)))
       (nelisp-wasm-unit--f64 (nelisp-wasm-unit--get node :a))
       (nelisp-wasm-unit--f64 (nelisp-wasm-unit--get node :b))
       (if (eq op 'f64-eq-eps)
           (progn
             (nelisp-wasm-unit--byte #xa1) (nelisp-wasm-unit--byte #x99)
             (nelisp-wasm-unit--const nelisp-aot-compiler--f64-1e-15-bits)
             (nelisp-wasm-unit--byte #xbf) (nelisp-wasm-unit--byte #x63))
         (nelisp-wasm-unit--byte
          (pcase op ('f64-lt #x63) ('f64-gt #x64) ('f64-le #x65) ('f64-ge #x66)
                 ('f64-eq #x61)
                 (_ (signal 'nelisp-wasm-unit-error (list :f64-cmp op))))))
       t))
    ('logic
     (let ((forms (nelisp-wasm-unit--get node :forms))
           (and-p (eq (nelisp-wasm-unit--get node :op) 'and))
           (opened 0))
       (while (cdr forms)
         (nelisp-wasm-unit--test (pop forms))
         (nelisp-wasm-unit--open #x04 'test)
         (setq opened (1+ opened))
         (unless and-p
           (nelisp-wasm-unit--byte #x41) (nelisp-wasm-unit--byte 1)
           (nelisp-wasm-unit--byte #x05)))
       (nelisp-wasm-unit--test (car forms))
       (dotimes (_ opened)
         (when and-p
           (nelisp-wasm-unit--byte #x05)
           (nelisp-wasm-unit--byte #x41) (nelisp-wasm-unit--byte 0))
         (nelisp-wasm-unit--close))
       t))))

(defun nelisp-wasm-unit--test (node)
  "Emit NODE as an i32 that is non-zero when NODE is."
  (or (nelisp-wasm-unit--test-op node)
      (progn (nelisp-wasm-unit--value node)
             (nelisp-wasm-unit--const 0)
             (nelisp-wasm-unit--byte #x52))))

(defun nelisp-wasm-unit--case-of (test)
  "Return (SLOT . N) when TEST is a comparison of a slot with the constant N."
  (when (and (eq (nelisp-wasm-unit--kind test) 'cmp)
             (eq (nelisp-wasm-unit--get test :op) '=))
    (let ((a (nelisp-wasm-unit--get test :a))
          (b (nelisp-wasm-unit--get test :b)))
      (when (eq (nelisp-wasm-unit--kind a) 'imm) (cl-rotatef a b))
      (and (eq (nelisp-wasm-unit--kind a) 'ref)
           (eq (nelisp-wasm-unit--kind b) 'imm)
           (<= 0 (nelisp-wasm-unit--get b :value) 100000)
           (cons (nelisp-wasm-unit--get a :slot) (nelisp-wasm-unit--get b :value))))))

(defun nelisp-wasm-unit--dispatch (node)
  "Return (SLOT ARMS . ELSE) when NODE is an if-chain worth a jump table."
  (let* ((first (nelisp-wasm-unit--case-of (nelisp-wasm-unit--get node :test)))
         (slot (car first)) (arms nil) (seen nil) (count 0) case)
    (when first
      (while (and (eq (nelisp-wasm-unit--kind node) 'if)
                  (setq case (nelisp-wasm-unit--case-of (nelisp-wasm-unit--get node :test)))
                  (eq (car case) slot))
        (unless (memq (cdr case) seen)
          (push (cdr case) seen)
          (setq count (1+ count))
          (push (cons (cdr case) (nelisp-wasm-unit--get node :then)) arms))
        (setq node (nelisp-wasm-unit--get node :else)))
      (when (and (>= count 5)
                 (<= (- (apply #'max seen) (apply #'min seen)) (* 12 count)))
        (cons slot (cons (nreverse arms) node))))))

(defun nelisp-wasm-unit--emit-dispatch (plan emit type)
  "Emit PLAN with EMIT for the arms; TYPE is the block type of the result."
  (let* ((arms (cadr plan)) (else (cddr plan))
         (low (apply #'min (mapcar #'car arms)))
         (high (apply #'max (mapcar #'car arms)))
         (local (nelisp-wasm-unit--local (car plan)))
         (count (length arms)) (i 0)
         (labels (make-vector (1+ (- high low)) count)))
    (dolist (arm arms)
      (aset labels (- (car arm) low) i)
      (setq i (1+ i)))
    (nelisp-wasm-unit--open #x02 type)
    (dotimes (_ (1+ count)) (nelisp-wasm-unit--open #x02 nil))
    (nelisp-wasm-unit--local-get local)
    (nelisp-wasm-unit--const low) (nelisp-wasm-unit--byte #x7d)
    (nelisp-wasm-unit--const (- high low)) (nelisp-wasm-unit--byte #x56)
    (nelisp-wasm-unit--byte #x0d) (nelisp-wasm-unit--u count)
    (nelisp-wasm-unit--local-get local)
    (nelisp-wasm-unit--byte #xa7)
    (nelisp-wasm-unit--byte #x41) (nelisp-wasm-unit--s low)
    (nelisp-wasm-unit--byte #x6b)
    (nelisp-wasm-unit--byte #x0e)
    (nelisp-wasm-unit--u (length labels))
    (mapc #'nelisp-wasm-unit--u labels)
    (nelisp-wasm-unit--u count)
    (setq i count)
    (dolist (arm arms)
      (nelisp-wasm-unit--close)
      (funcall emit (cdr arm))
      (nelisp-wasm-unit--byte #x0c) (nelisp-wasm-unit--u i)
      (setq i (1- i)))
    (nelisp-wasm-unit--close)
    (funcall emit else)
    (nelisp-wasm-unit--close)))

(defun nelisp-wasm-unit--branches (node emit type)
  "Emit the `if' or `cond' NODE, its results with EMIT and block TYPE."
  (if (eq (nelisp-wasm-unit--kind node) 'if)
      (let ((plan (nelisp-wasm-unit--dispatch node)))
        (if plan (nelisp-wasm-unit--emit-dispatch plan emit type)
          ;; Else-if chains nest: iterate, so that Lisp's stack does not.
          (let ((opened 0) (more t))
            (while more
              (nelisp-wasm-unit--test (nelisp-wasm-unit--get node :test))
              (nelisp-wasm-unit--open #x04 type)
              (setq opened (1+ opened))
              (funcall emit (nelisp-wasm-unit--get node :then))
              (nelisp-wasm-unit--byte #x05)
              (setq node (nelisp-wasm-unit--get node :else)
                    more (and (eq (nelisp-wasm-unit--kind node) 'if)
                              (not (nelisp-wasm-unit--dispatch node)))))
            (funcall emit node)
            (dotimes (_ opened) (nelisp-wasm-unit--close)))))
    (let ((opened 0) (clauses (nelisp-wasm-unit--get node :clauses)) done)
      (while (and clauses (not done))
        (let ((clause (pop clauses)))
          (if (eq (car clause) 'always)
              (progn (funcall emit (cdr clause)) (setq done t))
            (nelisp-wasm-unit--test (car clause))
            (nelisp-wasm-unit--open #x04 type)
            (setq opened (1+ opened))
            (funcall emit (cdr clause))
            (nelisp-wasm-unit--byte #x05))))
      (when (and type (not done)) (nelisp-wasm-unit--const 0))
      (dotimes (_ opened) (nelisp-wasm-unit--close)))))

(defun nelisp-wasm-unit--bindings (node)
  "Emit the assignments of a `let-rt' or `let-rt-n' NODE."
  (if (eq (nelisp-wasm-unit--kind node) 'let-rt)
      (nelisp-wasm-unit--set-slot (nelisp-wasm-unit--get node :slot)
                                  (nelisp-wasm-unit--get node :value-ir))
    (dolist (binding (nelisp-wasm-unit--get node :bindings))
      (nelisp-wasm-unit--set-slot (nth 1 binding) (nth 2 binding)))))

(defun nelisp-wasm-unit--scoped (node emit)
  "Emit the bindings of NODE and its body with EMIT, then free the locals.
A later binding may then use them.  Without this the dispatch functions
need thousands of locals, and an engine's memory grows with locals times
branches."
  (let ((slots (if (eq (nelisp-wasm-unit--kind node) 'let-rt)
                   (list (nelisp-wasm-unit--get node :slot))
                 (mapcar (lambda (b) (nth 1 b)) (nelisp-wasm-unit--get node :bindings))))
        new)
    (dolist (slot slots)
      (unless (gethash slot nelisp-wasm-unit--locals) (push slot new)))
    (nelisp-wasm-unit--bindings node)
    (funcall emit (nelisp-wasm-unit--get node :body))
    (dolist (slot (delete-dups new))
      (nelisp-wasm-unit--release (gethash slot nelisp-wasm-unit--locals))
      (remhash slot nelisp-wasm-unit--locals))))

(defun nelisp-wasm-unit--loop (node)
  "Emit the `while' NODE, which leaves nothing."
  (nelisp-wasm-unit--open #x02 nil)
  (nelisp-wasm-unit--open #x03 nil)
  (nelisp-wasm-unit--test (nelisp-wasm-unit--get node :test))
  (nelisp-wasm-unit--byte #x45)
  (nelisp-wasm-unit--byte #x0d) (nelisp-wasm-unit--byte 1)
  (mapc #'nelisp-wasm-unit--effect (nelisp-wasm-unit--get node :body))
  (nelisp-wasm-unit--byte #x0c) (nelisp-wasm-unit--byte 0)
  (nelisp-wasm-unit--close)
  (nelisp-wasm-unit--close))

(defun nelisp-wasm-unit--write (node)
  "Emit a memory write NODE, which leaves nothing."
  (nelisp-wasm-unit--memory
   (nelisp-wasm-unit--get node :ptr) (nelisp-wasm-unit--get node :offset)
   (list (nelisp-wasm-unit--get node :val))
   (pcase (nelisp-wasm-unit--kind node)
     ('ptr-write-u64 (nelisp-wasm-unit--access #x37 0))
     ('ptr-write-u32 (nelisp-wasm-unit--access #x3e 0))
     ('ptr-write-u16 (nelisp-wasm-unit--access #x3d 0))
     ('ptr-write-u8 (nelisp-wasm-unit--access #x3c 0)))))

(defun nelisp-wasm-unit--effect (node)
  "Emit NODE for its effects only."
  (pcase (nelisp-wasm-unit--kind node)
    ((or 'imm 'ref 'data-addr 'addr-of 'frame-alloc) nil)
    ((or 'if 'cond) (nelisp-wasm-unit--branches node #'nelisp-wasm-unit--effect nil))
    ('while (nelisp-wasm-unit--loop node))
    ((or 'let-rt 'let-rt-n)
     (nelisp-wasm-unit--scoped node #'nelisp-wasm-unit--effect))
    ((or 'value-seq 'seq)
     (mapc #'nelisp-wasm-unit--effect (nelisp-wasm-unit--get node :forms)))
    ('setq-local
     (nelisp-wasm-unit--set-slot (nelisp-wasm-unit--get node :slot)
                                 (nelisp-wasm-unit--get node :value-ir)))
    ((or 'ptr-write-u64 'ptr-write-u32 'ptr-write-u16 'ptr-write-u8)
     (nelisp-wasm-unit--write node))
    (_ (nelisp-wasm-unit--value node) (nelisp-wasm-unit--byte #x1a))))

(defun nelisp-wasm-unit--tail (node)
  "Emit NODE as the value of the function."
  (pcase (nelisp-wasm-unit--kind node)
    ((or 'if 'cond) (nelisp-wasm-unit--branches node #'nelisp-wasm-unit--tail 'value))
    ((or 'let-rt 'let-rt-n)
     (nelisp-wasm-unit--scoped node #'nelisp-wasm-unit--tail))
    ((or 'value-seq 'seq)
     (let ((forms (nelisp-wasm-unit--get node :forms)))
       (while (cdr forms) (nelisp-wasm-unit--effect (pop forms)))
       (nelisp-wasm-unit--tail (car forms))))
    ((guard (nelisp-wasm-unit--self-call-p node))
     (let ((args (nelisp-wasm-unit--get node :args)))
       (nelisp-wasm-unit--operands args)
       (dotimes (k nelisp-wasm-unit--params)
         (nelisp-wasm-unit--local-set (- nelisp-wasm-unit--params k 1)))
       (nelisp-wasm-unit--root-params)
       (nelisp-wasm-unit--byte #x0c)
       (nelisp-wasm-unit--u (- nelisp-wasm-unit--depth nelisp-wasm-unit--loop))))
    (_ (nelisp-wasm-unit--value node))))

(defun nelisp-wasm-unit--self-call-p (node)
  (and nelisp-wasm-unit--loop
       (eq (nelisp-wasm-unit--node-function node) nelisp-wasm-unit--name)
       (= (length (nelisp-wasm-unit--get node :args)) nelisp-wasm-unit--params)))

(defun nelisp-wasm-unit--tail-self-call-p (node)
  "Return non-nil when a tail position of NODE calls the current function."
  (pcase (nelisp-wasm-unit--kind node)
    ('if (or (nelisp-wasm-unit--tail-self-call-p (nelisp-wasm-unit--get node :then))
             (nelisp-wasm-unit--tail-self-call-p (nelisp-wasm-unit--get node :else))))
    ('cond (cl-some (lambda (c) (nelisp-wasm-unit--tail-self-call-p (cdr c)))
                    (nelisp-wasm-unit--get node :clauses)))
    ((or 'let-rt 'let-rt-n)
     (nelisp-wasm-unit--tail-self-call-p (nelisp-wasm-unit--get node :body)))
    ((or 'value-seq 'seq)
     (nelisp-wasm-unit--tail-self-call-p (car (last (nelisp-wasm-unit--get node :forms)))))
    (_ (let ((nelisp-wasm-unit--loop 0)) (nelisp-wasm-unit--self-call-p node)))))

(defun nelisp-wasm-unit--value (node)
  "Emit NODE, leaving one i64."
  (let ((kind (nelisp-wasm-unit--kind node)) helper)
    (pcase kind
      ('imm (nelisp-wasm-unit--const (nelisp-wasm-unit--get node :value)))
      ('ref
       (unless (eq (or (nelisp-wasm-unit--get node :class) 'gp) 'gp)
         (signal 'nelisp-wasm-unit-error (list :f64-ref nelisp-wasm-unit--name)))
       (nelisp-wasm-unit--local-get
        (nelisp-wasm-unit--local (nelisp-wasm-unit--get node :slot))))
      ((or 'if 'cond)
       (nelisp-wasm-unit--branches node #'nelisp-wasm-unit--value 'value))
      ((or 'cmp 'f64-cmp)
       (nelisp-wasm-unit--test-op node) (nelisp-wasm-unit--byte #xad))
      ('arith
       (let ((op (nelisp-wasm-unit--get node :op)))
         (nelisp-wasm-unit--operands (list (nelisp-wasm-unit--get node :a)
                                           (nelisp-wasm-unit--get node :b)))
         (nelisp-wasm-unit--byte
          (pcase op ('+ #x7c) ('- #x7d) ('* #x7e) ('/ #x7f) ((or 'mod '%) #x81)
                 ('logand #x83) ('logior #x84) ('logxor #x85)
                 (_ (signal 'nelisp-wasm-unit-error (list :arith op)))))))
      ('shift
       (nelisp-wasm-unit--operands (list (nelisp-wasm-unit--get node :a)
                                         (nelisp-wasm-unit--get node :b)))
       (nelisp-wasm-unit--byte
        (pcase (nelisp-wasm-unit--get node :op) ('shl #x86) ('sar #x87) ('shr #x88))))
      ('logic
       ;; The value is the deciding form's.
       (let ((forms (nelisp-wasm-unit--get node :forms))
             (and-p (eq (nelisp-wasm-unit--get node :op) 'and))
             (temp (nelisp-wasm-unit--temp)) (opened 0))
         (while (cdr forms)
           (if and-p (nelisp-wasm-unit--test (pop forms))
             (nelisp-wasm-unit--value (pop forms))
             (nelisp-wasm-unit--local-tee temp)
             (nelisp-wasm-unit--byte #x50))
           (nelisp-wasm-unit--open #x04 'value)
           (setq opened (1+ opened)))
         (nelisp-wasm-unit--value (car forms))
         (dotimes (_ opened)
           (nelisp-wasm-unit--byte #x05)
           (if and-p (nelisp-wasm-unit--const 0) (nelisp-wasm-unit--local-get temp))
           (nelisp-wasm-unit--close))
         ;; TEMP may be written again by a nested form, so only its own
         ;; innermost value is read: give it back after the last use.
         (nelisp-wasm-unit--release temp)))
      ((or 'let-rt 'let-rt-n)
       (nelisp-wasm-unit--scoped node #'nelisp-wasm-unit--value))
      ((or 'value-seq 'seq)
       (let ((forms (nelisp-wasm-unit--get node :forms)))
         (while (cdr forms) (nelisp-wasm-unit--effect (pop forms)))
         (nelisp-wasm-unit--value (car forms))))
      ('setq-local
       (nelisp-wasm-unit--effect node)
       (nelisp-wasm-unit--local-get
        (nelisp-wasm-unit--local (nelisp-wasm-unit--get node :slot))))
      ('while (nelisp-wasm-unit--loop node) (nelisp-wasm-unit--const 0))
      ((or 'ptr-read-u64 'ptr-read-u32 'ptr-read-u16 'ptr-read-u8)
       (nelisp-wasm-unit--memory
        (nelisp-wasm-unit--get node :ptr) (nelisp-wasm-unit--get node :offset) nil
        (pcase kind
          ('ptr-read-u64 (nelisp-wasm-unit--access #x29 0))
          ('ptr-read-u32 (nelisp-wasm-unit--access #x35 0))
          ('ptr-read-u16 (nelisp-wasm-unit--access #x33 0))
          ('ptr-read-u8 (nelisp-wasm-unit--access #x31 0)))))
      ((or 'ptr-write-u64 'ptr-write-u32 'ptr-write-u16 'ptr-write-u8)
       (nelisp-wasm-unit--write node) (nelisp-wasm-unit--const 1))
      ('data-addr
       (nelisp-wasm-unit--const
        (nelisp-wasm-unit--data-address (nelisp-wasm-unit--get node :name))))
      ('addr-of
       (nelisp-wasm-unit--const
        (nelisp-wasm-unit--pointer
         (nelisp-wasm-unit--symbol (nelisp-wasm-unit--get node :name)))))
      ('frame-alloc
       (nelisp-wasm-unit--local-get nelisp-wasm-unit--frame-local)
       (nelisp-wasm-unit--const (* 8 (nelisp-wasm-unit--get node :base)))
       (nelisp-wasm-unit--byte #x7c))
      ('aot-current-sp (nelisp-wasm-unit--byte #x23) (nelisp-wasm-unit--byte 0))
      ;; An f64 argument travels as its bits.
      ((or 'f64-binop 'bits-to-f64 'i64-to-f64 'f64-call)
       (nelisp-wasm-unit--f64 node) (nelisp-wasm-unit--byte #xbd))
      ('f64-bits
       (nelisp-wasm-unit--f64 (nelisp-wasm-unit--get node :f64-expr))
       (nelisp-wasm-unit--byte #xbd))
      ('f64-to-i64-trunc
       ;; Out of range gives x86's "integer indefinite" value.
       (let ((temp (nelisp-wasm-unit--temp)))
         (nelisp-wasm-unit--f64 (nelisp-wasm-unit--get node :f64-expr))
         (nelisp-wasm-unit--byte #xbd) (nelisp-wasm-unit--local-tee temp)
         (nelisp-wasm-unit--byte #xbf) (nelisp-wasm-unit--byte #x99)
         (nelisp-wasm-unit--const #x43e0000000000000)
         (nelisp-wasm-unit--byte #xbf) (nelisp-wasm-unit--byte #x63)
         (nelisp-wasm-unit--open #x04 'value)
         (nelisp-wasm-unit--local-get temp) (nelisp-wasm-unit--byte #xbf)
         (nelisp-wasm-unit--byte #xb0)
         (nelisp-wasm-unit--byte #x05)
         (nelisp-wasm-unit--const #x8000000000000000)
         (nelisp-wasm-unit--close)
         (nelisp-wasm-unit--release temp)))
      ('cons-cdr-raw
       (nelisp-wasm-unit--value (nelisp-wasm-unit--get node :ptr))
       (unless (nelisp-wasm-unit--get node :from-box)
         (nelisp-wasm-unit--call 'nlw_op_cons_payload 1))
       (nelisp-wasm-unit--call 'nlw_op_cons_next 1))
      ('sexp-write-float
       (nelisp-wasm-unit--value (nelisp-wasm-unit--get node :slot))
       (nelisp-wasm-unit--f64 (nelisp-wasm-unit--get node :value))
       (nelisp-wasm-unit--byte #xbd)
       (nelisp-wasm-unit--call 'nl_sexp_write_float 2))
      ('atomic-fetch-add
       ;; One thread: a plain read and write.
       (let ((address (nelisp-wasm-unit--temp)) (old (nelisp-wasm-unit--temp))
             (delta (nelisp-wasm-unit--temp)))
         (nelisp-wasm-unit--operands (list (nelisp-wasm-unit--get node :ptr)
                                           (nelisp-wasm-unit--get node :delta)))
         (nelisp-wasm-unit--local-set delta) (nelisp-wasm-unit--local-tee address)
         (nelisp-wasm-unit--byte #xa7)
         (nelisp-wasm-unit--local-get address) (nelisp-wasm-unit--byte #xa7)
         (funcall (nelisp-wasm-unit--access #x29 0) 0)
         (nelisp-wasm-unit--local-tee old)
         (nelisp-wasm-unit--local-get delta) (nelisp-wasm-unit--byte #x7c)
         (funcall (nelisp-wasm-unit--access #x37 0) 0)
         (nelisp-wasm-unit--local-get old)
         (mapc #'nelisp-wasm-unit--release (list delta old address))))
      ('atomic-compare-exchange
       (let ((address (nelisp-wasm-unit--temp)) (expected (nelisp-wasm-unit--temp))
             (new (nelisp-wasm-unit--temp)))
         (nelisp-wasm-unit--operands (list (nelisp-wasm-unit--get node :ptr)
                                           (nelisp-wasm-unit--get node :expected)
                                           (nelisp-wasm-unit--get node :new-val)))
         (nelisp-wasm-unit--local-set new) (nelisp-wasm-unit--local-set expected)
         (nelisp-wasm-unit--local-tee address) (nelisp-wasm-unit--byte #xa7)
         (funcall (nelisp-wasm-unit--access #x29 0) 0)
         (nelisp-wasm-unit--local-get expected) (nelisp-wasm-unit--byte #x51)
         (nelisp-wasm-unit--open #x04 'value)
         (nelisp-wasm-unit--local-get address) (nelisp-wasm-unit--byte #xa7)
         (nelisp-wasm-unit--local-get new)
         (funcall (nelisp-wasm-unit--access #x37 0) 0)
         (nelisp-wasm-unit--const 1) (nelisp-wasm-unit--byte #x05)
         (nelisp-wasm-unit--const 0) (nelisp-wasm-unit--close)
         (mapc #'nelisp-wasm-unit--release (list new expected address))))
      ('syscall-direct
       (nelisp-wasm-unit--operands
        (mapcar (lambda (key)
                  (or (nelisp-wasm-unit--get node key)
                      (nelisp-aot-compiler--make-ir 'imm :value 0)))
                '(:nr :a0 :a1 :a2 :a3 :a4 :a5)))
       (nelisp-wasm-unit--byte #x10) (nelisp-wasm-unit--u 0))
      ((or 'call 'extern-call)
       (let ((args (nelisp-wasm-unit--get node :args))
             (fn (nelisp-wasm-unit--get node :fn-value)))
         (if (not fn)
             (progn (nelisp-wasm-unit--operands args)
                    (nelisp-wasm-unit--call
                     (nelisp-wasm-unit--symbol (nelisp-wasm-unit--get node :name))
                     (length args)))
           (let ((zeros (make-list (- nelisp-wasm-unit--table-arity (length args))
                                   (nelisp-aot-compiler--make-ir 'imm :value 0))))
             (nelisp-wasm-unit--operands (append args zeros (list fn)))
             (nelisp-wasm-unit--byte #xa7)
             (nelisp-wasm-unit--byte #x41) (nelisp-wasm-unit--byte 4)
             (nelisp-wasm-unit--byte #x76)
             (nelisp-wasm-unit--byte #x11)
             (nelisp-wasm-unit--u nelisp-wasm-unit--table-arity)
             (nelisp-wasm-unit--byte 0)))))
      ((guard (setq helper (assq kind nelisp-wasm-unit--helpers)))
       (nelisp-wasm-unit--operands
        (mapcar (lambda (key) (nelisp-wasm-unit--get node key)) (cddr helper)))
       (nelisp-wasm-unit--call (cadr helper) (length (cddr helper))))
      ((guard (setq helper (assq kind nelisp-wasm-unit--literal-helpers)))
       (let* ((bytes (nelisp-wasm-unit--get node :bytes))
              (address (nelisp-aot-compiler--make-ir
                        'imm :value (nelisp-wasm-unit--literal bytes)))
              (count (nelisp-aot-compiler--make-ir 'imm :value (length bytes)))
              (place (nelisp-wasm-unit--get node (nth 2 helper))))
         (nelisp-wasm-unit--operands
          (if (eq (nth 3 helper) 'last) (list address count place)
            (list place address count)))
         (nelisp-wasm-unit--call (cadr helper) 3)))
      (_ (signal 'nelisp-wasm-unit-error
                 (list :kind kind nelisp-wasm-unit--name))))))

;;; Functions

(defun nelisp-wasm-unit--root-params ()
  (when nelisp-wasm-unit--roots
    (dotimes (i nelisp-wasm-unit--params)
      (nelisp-wasm-unit--store-root (* 8 i) i))))

(defun nelisp-wasm-unit--body (defun-ir)
  "Return the wasm code entry of DEFUN-IR."
  (let* ((nelisp-wasm-unit--name (nelisp-wasm-unit--symbol (nelisp-wasm-unit--get defun-ir :name)))
         (nelisp-wasm-unit--params (length (nelisp-wasm-unit--get defun-ir :param-regs)))
         (slots (+ nelisp-wasm-unit--params
                   (or (nelisp-wasm-unit--get defun-ir :rt-slot-count) 0)))
         (body (nelisp-wasm-unit--get defun-ir :body))
         (nelisp-wasm-unit--locals (make-hash-table))
         (nelisp-wasm-unit--next-local (1+ nelisp-wasm-unit--params))
         (nelisp-wasm-unit--free-temps nil)
         (nelisp-wasm-unit--collects (make-hash-table :test 'eq))
         (nelisp-wasm-unit--roots (nelisp-wasm-unit--collects-p body))
         (nelisp-wasm-unit--frame-local nelisp-wasm-unit--params)
         (nelisp-wasm-unit--spill-base (* 8 slots))
         (nelisp-wasm-unit--spill-depth 0)
         (nelisp-wasm-unit--spill-max 0)
         (nelisp-wasm-unit--depth 0)
         (nelisp-wasm-unit--loop (and (nelisp-wasm-unit--tail-self-call-p body) 1))
         (framed (or nelisp-wasm-unit--roots
                     (let (found)
                       (nelisp-aot-compiler--walk-ir
                        body (lambda (n) (when (eq (aref n 0) 'frame-alloc) (setq found t))))
                       found)))
         code)
    (when (eq (nelisp-wasm-unit--get defun-ir :param-class) 'f64)
      (signal 'nelisp-wasm-unit-error (list :f64-parameters nelisp-wasm-unit--name)))
    (dotimes (i nelisp-wasm-unit--params) (puthash i i nelisp-wasm-unit--locals))
    (setq code
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (nelisp-wasm-unit--root-params)
            (when nelisp-wasm-unit--loop (nelisp-wasm-unit--open #x03 'value))
            (nelisp-wasm-unit--tail body)
            (when nelisp-wasm-unit--loop (nelisp-wasm-unit--close))
            (buffer-string)))
    (let ((frame (* 16 (/ (+ (* 8 (+ slots nelisp-wasm-unit--spill-max)) 15) 16)))
          (extra (- nelisp-wasm-unit--next-local nelisp-wasm-unit--params)))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (nelisp-wasm-unit--byte 1) (nelisp-wasm-unit--u extra) (nelisp-wasm-unit--byte #x7e)
        (when framed
          (nelisp-wasm-unit--byte #x23) (nelisp-wasm-unit--byte 0)
          (nelisp-wasm-unit--const frame) (nelisp-wasm-unit--byte #x7d)
          (nelisp-wasm-unit--local-tee nelisp-wasm-unit--frame-local)
          (nelisp-wasm-unit--byte #x24) (nelisp-wasm-unit--byte 0))
        (insert code)
        (when framed
          (nelisp-wasm-unit--local-get nelisp-wasm-unit--frame-local)
          (nelisp-wasm-unit--const frame) (nelisp-wasm-unit--byte #x7c)
          (nelisp-wasm-unit--byte #x24) (nelisp-wasm-unit--byte 0))
        (nelisp-wasm-unit--byte #x0b)
        (buffer-string)))))

(defun nelisp-wasm-unit--thunk (name)
  "Return the code entry of the table thunk of NAME."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (nelisp-wasm-unit--byte 0)
    (dotimes (i (gethash name nelisp-wasm-unit--arities)) (nelisp-wasm-unit--local-get i))
    (nelisp-wasm-unit--byte #x10)
    (nelisp-wasm-unit--u (nelisp-wasm-unit--function-index name))
    (nelisp-wasm-unit--byte #x0b)
    (buffer-string)))

(defun nelisp-wasm-unit--stub (number)
  "Return the code entry of undefined function NUMBER, which reports itself."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (nelisp-wasm-unit--byte 0)
    (nelisp-wasm-unit--const (- -1 number))
    (dotimes (_ 6) (nelisp-wasm-unit--const 0))
    (nelisp-wasm-unit--byte #x10) (nelisp-wasm-unit--u 0)
    (nelisp-wasm-unit--byte #x1a)
    (nelisp-wasm-unit--byte 0)
    (nelisp-wasm-unit--byte #x0b)
    (buffer-string)))

;;; Linking

(defun nelisp-wasm-unit--section (id emit)
  "Insert section ID holding what EMIT inserts."
  (let ((payload (with-temp-buffer
                   (set-buffer-multibyte nil) (funcall emit) (buffer-string))))
    (nelisp-wasm-unit--byte id)
    (nelisp-wasm-unit--u (length payload))
    (insert payload)))

(defun nelisp-wasm-unit--vector (entries)
  "Insert ENTRIES, byte strings, each after its size."
  (nelisp-wasm-unit--u (length entries))
  (dolist (entry entries)
    (nelisp-wasm-unit--u (length entry))
    (insert entry)))

(defun nelisp-wasm-unit--name (name)
  (nelisp-wasm-unit--u (length name)) (insert name))

(defun nelisp-wasm-unit--layout (units)
  "Place the data sections of UNITS; return (CHUNKS . END).
CHUNKS is a list of (ADDRESS . BYTES)."
  (let ((address nelisp-wasm-unit-stack-top) chunks)
    (dolist (kind '(rodata data bss))
      (dolist (unit units)
        (let ((payload (cdr (assq kind (plist-get unit :sections)))))
          (when (and payload (not (equal payload 0)) (not (equal payload "")))
            (setq address (* 64 (/ (+ address 63) 64)))
            (dolist (symbol (plist-get unit :symbols))
              (when (eq (plist-get symbol :section) kind)
                (when (gethash (intern (plist-get symbol :name)) nelisp-wasm-unit--data)
                  (signal 'nelisp-wasm-unit-error
                          (list :duplicate-data (plist-get symbol :name))))
                (puthash (intern (plist-get symbol :name))
                         (+ address (plist-get symbol :value))
                         nelisp-wasm-unit--data)))
            (if (integerp payload) (setq address (+ address payload))
              (push (list address (string-to-unibyte (concat payload)) unit kind) chunks)
              (setq address (+ address (length payload))))))))
    (cons (nreverse chunks) address)))

(defun nelisp-wasm-unit--relocate (chunk)
  "Return the bytes of CHUNK with its unit's 64-bit relocations applied."
  (pcase-let ((`(,_ ,bytes ,unit ,kind) chunk))
    (dolist (reloc (plist-get unit :relocs) bytes)
      (when (eq (or (plist-get reloc :section) 'text) kind)
        (unless (memq (plist-get reloc :type) '(abs64 r64))
          (signal 'nelisp-wasm-unit-error (list :relocation (plist-get reloc :type))))
        (let* ((name (nelisp-wasm-unit--symbol (plist-get reloc :symbol)))
               (value (+ (or (gethash name nelisp-wasm-unit--data)
                             (nelisp-wasm-unit--pointer name))
                         (or (plist-get reloc :addend) 0))))
          (dotimes (k 8)
            (aset bytes (+ (plist-get reloc :offset) k) (logand (ash value (* -8 k)) 255))))))))

(cl-defun nelisp-wasm-unit-link (defuns units file &key entry names)
  "Write to FILE the module of DEFUNS, IR nodes, and the data of UNITS.
ENTRY is the function exported as `start'.  NAMES non-nil adds a name
section.  Return a plist of facts about the module."
  (let* ((nelisp-wasm-unit--functions (make-hash-table :test 'eq))
         (nelisp-wasm-unit--arities (make-hash-table :test 'eq))
         (nelisp-wasm-unit--collecting (make-hash-table :test 'eq))
         (nelisp-wasm-unit--table (make-hash-table :test 'eq))
         (nelisp-wasm-unit--table-names nil)
         (nelisp-wasm-unit--table-arity 0)
         (nelisp-wasm-unit--data (make-hash-table :test 'eq))
         (nelisp-wasm-unit--literals (make-hash-table :test 'equal))
         (nelisp-wasm-unit--literal-chunks nil)
         (nelisp-wasm-unit--missing (make-hash-table :test 'eq))
         (nelisp-wasm-unit--warnings nil)
         (layout (nelisp-wasm-unit--layout units))
         (chunks (car layout))
         (nelisp-wasm-unit--literal-end (* 64 (/ (+ (cdr layout) 63) 64)))
         (literal-start nelisp-wasm-unit--literal-end)
         (index 1) kept missing bodies)
    ;; Function 0 is the host call.
    (dolist (d defuns)
      (let ((name (nelisp-wasm-unit--symbol (nelisp-wasm-unit--get d :name))))
        (if (gethash name nelisp-wasm-unit--functions)
            (push (list :duplicate name) nelisp-wasm-unit--warnings)
          (puthash name index nelisp-wasm-unit--functions)
          (puthash name (length (nelisp-wasm-unit--get d :param-regs))
                   nelisp-wasm-unit--arities)
          (setq index (1+ index))
          (push d kept))))
    (setq defuns (nreverse kept))
    (nelisp-wasm-unit--find-collecting defuns)
    ;; Calls to nothing, and the arity of the table's type.
    (let ((seen (make-hash-table :test 'eq)))
      (dolist (d defuns)
        (nelisp-aot-compiler--walk-ir
         d (lambda (node)
             (let ((name (nelisp-wasm-unit--node-function node)))
               (cond
                ((eq name 'pointer)
                 (setq nelisp-wasm-unit--table-arity
                       (max nelisp-wasm-unit--table-arity
                            (length (nelisp-wasm-unit--get node :args)))))
                ((and name (not (gethash name nelisp-wasm-unit--functions))
                      (not (gethash name seen)))
                 (puthash name t seen)
                 (push name missing)))
               (when (memq (aref node 0) '(addr-of data-addr))
                 (let ((target (nelisp-wasm-unit--symbol (nelisp-wasm-unit--get node :name))))
                   (setq nelisp-wasm-unit--table-arity
                         (max nelisp-wasm-unit--table-arity
                              (or (gethash target nelisp-wasm-unit--arities) 0))))))))))
    (setq missing (nreverse missing))
    (dolist (name missing)
      (puthash name index nelisp-wasm-unit--missing)
      (puthash name 0 nelisp-wasm-unit--arities)
      (setq index (1+ index)))
    (dolist (d defuns) (push (nelisp-wasm-unit--body d) bodies))
    (dotimes (i (length missing)) (push (nelisp-wasm-unit--stub i) bodies))
    (let* ((data (mapcar (lambda (chunk) (cons (car chunk) (nelisp-wasm-unit--relocate chunk)))
                         chunks))
           (table (reverse nelisp-wasm-unit--table-names))
           (types (max 7 (apply #'max nelisp-wasm-unit--table-arity
                                (mapcar (lambda (d) (gethash (nelisp-wasm-unit--symbol
                                                              (nelisp-wasm-unit--get d :name))
                                                             nelisp-wasm-unit--arities))
                                        defuns))))
           (end (* 65536 (/ (+ nelisp-wasm-unit--literal-end 65535) 65536)))
           (coding-system-for-write 'binary))
      (dolist (name table) (push (nelisp-wasm-unit--thunk name) bodies))
      (setq bodies (nreverse bodies))
      (when nelisp-wasm-unit--literal-chunks
        (setq data (append data (list (cons literal-start
                                            (apply #'concat (reverse nelisp-wasm-unit--literal-chunks)))))))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert "\0asm" 1 0 0 0)
        ;; Type N takes N words and returns one.
        (nelisp-wasm-unit--section
         1 (lambda ()
             (nelisp-wasm-unit--u (1+ types))
             (dotimes (n (1+ types))
               (nelisp-wasm-unit--byte #x60)
               (nelisp-wasm-unit--u n)
               (dotimes (_ n) (nelisp-wasm-unit--byte #x7e))
               (insert 1 #x7e))))
        (nelisp-wasm-unit--section
         2 (lambda ()
             (nelisp-wasm-unit--u 1)
             (nelisp-wasm-unit--name "env") (nelisp-wasm-unit--name "syscall")
             (insert 0 7)))
        (nelisp-wasm-unit--section
         3 (lambda ()
             (nelisp-wasm-unit--u (length bodies))
             (dolist (d defuns)
               (nelisp-wasm-unit--u
                (gethash (nelisp-wasm-unit--symbol (nelisp-wasm-unit--get d :name))
                         nelisp-wasm-unit--arities)))
             (dolist (_ missing) (nelisp-wasm-unit--u 0))
             (dolist (_ table) (nelisp-wasm-unit--u nelisp-wasm-unit--table-arity))))
        (nelisp-wasm-unit--section
         4 (lambda ()
             (insert 1 #x70 0) (nelisp-wasm-unit--u (1+ (length table)))))
        (nelisp-wasm-unit--section
         5 (lambda ()
             (insert 1 1) (nelisp-wasm-unit--u (/ end 65536)) (nelisp-wasm-unit--u 65536)))
        (nelisp-wasm-unit--section
         6 (lambda ()
             (insert 1 #x7e 1)
             (nelisp-wasm-unit--const nelisp-wasm-unit-stack-top)
             (nelisp-wasm-unit--byte #x0b)))
        (nelisp-wasm-unit--section
         7 (lambda ()
             (nelisp-wasm-unit--u 3)
             (nelisp-wasm-unit--name "memory") (insert 2 0)
             (nelisp-wasm-unit--name "sp") (insert 3 0)
             (nelisp-wasm-unit--name "start") (nelisp-wasm-unit--byte 0)
             (nelisp-wasm-unit--u (nelisp-wasm-unit--function-index entry))))
        (nelisp-wasm-unit--section
         9 (lambda ()
             (insert 1 0 #x41 1 #x0b)
             (nelisp-wasm-unit--u (length table))
             (dotimes (i (length table)) (nelisp-wasm-unit--u (+ index i)))))
        (nelisp-wasm-unit--section 10 (lambda () (nelisp-wasm-unit--vector bodies)))
        (nelisp-wasm-unit--section
         11 (lambda ()
              (nelisp-wasm-unit--u (length data))
              (dolist (chunk data)
                (insert 0 #x41) (nelisp-wasm-unit--s (car chunk)) (nelisp-wasm-unit--byte #x0b)
                (nelisp-wasm-unit--u (length (cdr chunk)))
                (insert (cdr chunk)))))
        (when names
          (nelisp-wasm-unit--section
           0 (lambda ()
               (nelisp-wasm-unit--name "name")
               (nelisp-wasm-unit--section
                1 (lambda ()
                    (let ((all (append '(syscall)
                                       (mapcar (lambda (d) (nelisp-wasm-unit--get d :name)) defuns)
                                       missing table))
                          (i 0))
                      (nelisp-wasm-unit--u (length all))
                      (dolist (name all)
                        (nelisp-wasm-unit--u i)
                        (nelisp-wasm-unit--name (format "%s" name))
                        (setq i (1+ i)))))))))
        (write-region (point-min) (point-max) file nil 'silent)
        (list :size (buffer-size) :functions (length bodies) :missing missing
              :table (length table) :table-arity nelisp-wasm-unit--table-arity
              :data-end end :warnings (nreverse nelisp-wasm-unit--warnings))))))

;;; Operations

(defconst nelisp-wasm-unit-operations
  '(seq
    (defun nlw_op_vectorlike_payload (v)
      (if (= (logand v 7) 6) (- v 6) (ptr-read-u64 v 8)))
    (defun nlw_op_vectorlike_length (v)
      (sar (ptr-read-u64 (nlw_op_vectorlike_payload v) 0) 8))
    (defun nlw_op_sexp_tag (v)
      (if (= (logand v 1) 1)
          (if (= (logand v 3) 1) 2 (if (= v 3) 0 1))
        (if (= (logand v 7) 2) 7
          (logand (ptr-read-u8 (if (= (logand v 7) 6) (- v 6) v) 0) 63))))
    (defun nlw_op_int_make (slot val)
      (seq (ptr-write-u8 slot 0 2) (ptr-write-u64 slot 8 val) slot))
    (defun nlw_op_int_unwrap (v)
      (if (= (logand v 1) 0) (ptr-read-u64 v 8) (sar v 2)))
    (defun nlw_op_float_unwrap (v) (ptr-read-u64 v 8))
    (defun nlw_op_write_nil (slot) (seq (ptr-write-u8 slot 0 0) slot))
    (defun nlw_op_write_t (slot) (seq (ptr-write-u8 slot 0 1) slot))
    (defun nl_sexp_write_float (slot bits)
      (seq (ptr-write-u64 slot 0 3) (ptr-write-u64 slot 8 bits)
           (ptr-write-u64 slot 16 0) (ptr-write-u64 slot 24 0) slot))
    (defun nlw_op_cons_payload (v)
      (if (= (logand v 7) 2) (- v 2) (ptr-read-u64 v 8)))
    (defun nlw_op_cons_null_p (v) (= (nlw_op_sexp_tag v) 0))
    (defun nlw_op_cons_car (v slot)
      (seq (extern-call nl_sexp_clone_into (ptr-read-u64 (nlw_op_cons_payload v) 0) slot) slot))
    (defun nlw_op_cons_cdr (v slot)
      (seq (extern-call nl_sexp_clone_into (ptr-read-u64 (nlw_op_cons_payload v) 8) slot) slot))
    ;; The cons payload in the cdr of BOX, or 0.
    (defun nlw_op_cons_next (box)
      (nlw_op_cons_payload_or_0 (ptr-read-u64 box 8)))
    (defun nlw_op_cons_make (car-ptr cdr-ptr slot)
      (let ((box (extern-call nl_alloc_consbox)))
        (seq (extern-call nl_val_clone_into car-ptr box)
             (extern-call nl_val_clone_into cdr-ptr (+ box 8))
             (ptr-write-u8 slot 0 7) (ptr-write-u64 slot 8 box) slot)))
    (defun nlw_op_cons_set_car (handle val)
      (seq (extern-call nl_consbox_set_car (nlw_op_cons_payload handle) val) handle))
    (defun nlw_op_cons_set_cdr (handle val)
      (seq (extern-call nl_consbox_set_cdr (nlw_op_cons_payload handle) val) handle))
    (defun nlw_op_cons_payload_or_0 (v)
      (if (= (logand v 7) 2) (- v 2)
        (if (/= (logand v 7) 0) 0
          (if (= (ptr-read-u8 v 0) 7) (ptr-read-u64 v 8) 0))))
    (defun nlw_op_record_payload_or_0 (v)
      (if (= (logand v 7) 2) 0
        (if (= (logand v 7) 6)
            (if (= (logand (ptr-read-u8 (- v 6) 0) 63) 12) (- v 6) 0)
          (if (= (ptr-read-u8 v 0) 12) (ptr-read-u64 v 8) 0))))
    (defun nlw_op_box (slot tag payload)
      (seq (ptr-write-u8 slot 0 tag) (ptr-write-u64 slot 8 payload) slot))
    (defun nlw_op_record_make (tag-ptr count slot)
      (nlw_op_box slot 12 (extern-call nl_alloc_record tag-ptr count)))
    (defun nlw_op_vector_make (cap slot)
      (nlw_op_box slot 8 (extern-call nl_alloc_vector cap)))
    (defun nlw_op_cell_make (val slot)
      (nlw_op_box slot 11 (extern-call nl_alloc_cell val)))
    (defun nlw_op_record_slot_ref (v i slot)
      (seq (extern-call nl_sexp_clone_into (extern-call nl_record_slot_ptr v i) slot) slot))
    (defun nlw_op_vector_slot_ref (v i slot)
      (seq (extern-call nl_sexp_clone_into (extern-call nl_vector_slot_ptr v i) slot) slot))
    (defun nlw_op_record_slot_set (v i val)
      (seq (extern-call nl_record_set_slot (nlw_op_vectorlike_payload v) i val) 1))
    (defun nlw_op_vector_slot_set (v i val)
      (seq (extern-call nl_vector_set_slot (nlw_op_vectorlike_payload v) i val) 1))
    (defun nlw_op_cell_value (v slot)
      (seq (extern-call nl_cell_get_value v slot) slot))
    (defun nlw_op_cell_set_value (v val)
      (seq (extern-call nl_cell_set_value (ptr-read-u64 v 8) val) v))
    (defun nlw_op_cell_null_p (v) (= (ptr-read-u64 (ptr-read-u64 v 8) 0) 3))
    (defun nlw_op_mut_str_push_byte (p b)
      (seq (extern-call nl_mut_str_push_byte p b) 1))
    (defun nlw_op_mut_str_push_codepoint (p c)
      (seq (extern-call nl_mut_str_push_codepoint p c) 1))
    ;; A String WORD (low bits 100): size, size_byte and data at -4, +4, +20.
    (defun nlw_op_string_length (w)
      (let ((n (ptr-read-u64 (- w 4) 8)))
        (if (< n 0) (logand (ptr-read-u64 (- w 4) 0) 9223372036854775807) n)))
    (defun nlw_op_str_len (v)
      (let ((w (if (= (logand v 7) 6) (ptr-read-u64 (- v 6) 8) v)))
        (if (= (logand w 7) 4) (nlw_op_string_length w) (ptr-read-u64 w 24))))
    (defun nlw_op_bytes_eq (a b n)
      (let ((i 0))
        (seq (while (and (< i n) (= (ptr-read-u8 a i) (ptr-read-u8 b i)))
               (setq i (+ i 1)))
             (= i n))))
    (defun nlw_op_str_eq (a b)
      (if (= (ptr-read-u64 a 24) (ptr-read-u64 b 24))
          (nlw_op_bytes_eq (ptr-read-u64 a 16) (ptr-read-u64 b 16) (ptr-read-u64 a 24))
        0))
    (defun nlw_op_symbol_eq (a b)
      (if (or (= (logand a 7) 6) (= (logand b 7) 6))
          (extern-call nl_symbol_word_eq a b)
        (if (and (= (logand a 7) 0) (= (logand b 7) 0)
                 (= (ptr-read-u8 a 0) 4) (= (ptr-read-u8 b 0) 4))
            (nlw_op_str_eq a b)
          0)))
    ;; The name of a symbol object (kind 4 or 16) is in its second word.
    (defun nlw_op_symbol_object_p (v)
      (if (= (logand v 7) 6)
          (let ((k (ptr-read-u8 (- v 6) 0))) (or (= k 4) (= k 16)))
        0))
    (defun nlw_op_word_name_eq (w bytes n)
      (if (= (logand w 7) 4)
          (if (= (nlw_op_string_length w) n)
              (nlw_op_bytes_eq (ptr-read-u64 (- w 4) 24) bytes n)
            0)
        0))
    (defun nlw_op_view_name_eq (v bytes n)
      (if (= (ptr-read-u64 v 24) n)
          (nlw_op_bytes_eq (ptr-read-u64 v 16) bytes n)
        0))
    (defun nlw_op_symbol_name_eq (v bytes n)
      (if (nlw_op_symbol_object_p v)
          (nlw_op_word_name_eq (ptr-read-u64 (- v 6) 8) bytes n)
        (if (= (logand v 7) 0)
            (if (= (ptr-read-u8 v 0) 4) (nlw_op_view_name_eq v bytes n) 0)
          0)))
    (defun nlw_op_sexp_name_eq (v bytes n)
      (let ((w (if (nlw_op_symbol_object_p v) (ptr-read-u64 (- v 6) 8) v)))
        (if (= (logand w 7) 4) (nlw_op_word_name_eq w bytes n)
          (if (= (logand w 7) 0)
              (let ((k (ptr-read-u8 w 0)))
                (if (or (= k 4) (= k 5) (= k 14)) (nlw_op_view_name_eq w bytes n) 0))
            0))))
    ;; The stack map table holds x86 return addresses; here it is empty.
    (defun nl_stackmap_base () (data-addr nl_stackmap_state)))
  "The IR's compound operations, in the raw language itself.
Each follows the inline sequence that the native emitters produce.")

(provide 'nelisp-wasm-unit)
;;; nelisp-wasm-unit.el ends here
