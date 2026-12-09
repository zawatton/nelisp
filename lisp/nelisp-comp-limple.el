;;; nelisp-comp-limple.el --- Normalize finalized GNU LIMPLE -*- lexical-binding: t; -*-

(require 'comp)
(require 'nelisp-eln-limple-code)

(defconst nelisp-comp-limple--runtime-helpers
  '(push_handler pop_handler fetch_handler setjmp specbind helper_unbind_n
    record_unwind_current_buffer record_unwind_protect_excursion
    record_unwind_protect record_unwind_protect_ptr record_unwind_protect_int
    helper_save_restriction helper_unwind_protect helper_sanitizer_assert
    helper_PSEUDOVECTOR_TYPEP_XUNTAG helper_GET_SYMBOL_WITH_POSITION
    save_restriction save_restriction_save unwind_to_catch slow_eq
    maybe_gc maybe_quit set_internal internal_set_lisp_symbol)
  "Compiler helper calls that need an explicit NeLisp implementation.")

(defvar nelisp-comp-limple--function)
(defvar nelisp-comp-limple--block)
(defvar nelisp-comp-limple--instruction)
(defvar nelisp-comp-limple--context)
(defvar nelisp-comp-limple--locals)
(defvar nelisp-comp-limple--arity)
(defvar nelisp-comp-limple--rest)
(defvar nelisp-comp-limple--constants)
(defvar nelisp-comp-limple--relocations)
(defvar nelisp-comp-limple--call-width)
(defvar nelisp-comp-backend--operator-lowerers)

(defun nelisp-comp-limple--error (reason)
  (signal 'native-ice
          (list reason
                (comp-func-name nelisp-comp-limple--function)
                nelisp-comp-limple--block
                nelisp-comp-limple--instruction)))

(defun nelisp-comp-limple--constant (object)
  "Return a rooted reference to OBJECT through the finalized relocations."
  (let* ((location
          (catch 'location
            (dolist (entry
                     (cons (cons 'persistent
                                 (comp-ctxt-d-default nelisp-comp-limple--context))
                           (when (eq (comp-func-name nelisp-comp-limple--function)
                                     'top-level-run)
                             (list (cons 'ephemeral
                                         (comp-ctxt-d-ephemeral
                                          nelisp-comp-limple--context))))))
              (let ((index (gethash object (comp-data-container-idx (cdr entry)))))
                (when (integerp index)
                  (throw 'location (cons (car entry) index)))))))
         (key (or location (cons 'literal object))))
    ;; Lambda indexes and compiler-supplied fixnums and symbols can be
    ;; literals. An ordinary function can outlive the ephemeral container.
    (unless (or location (fixnump object) (symbolp object))
      (nelisp-comp-limple--error "Constant has no materializable relocation"))
    (nelisp-comp-limple--relocation-root key)))

(defun nelisp-comp-limple--relocation-root (key)
  (or (gethash key nelisp-comp-limple--constants)
        (let ((slot (+ 1 nelisp-comp-limple--arity nelisp-comp-limple--locals
                       (hash-table-count nelisp-comp-limple--constants))))
          (puthash key slot nelisp-comp-limple--constants)
          (push (cons slot key) nelisp-comp-limple--relocations)
          slot)))

(defun nelisp-comp-limple--local (operand)
  "Return the root slot allocated to OPERAND, including the scratch slot."
  (let ((slot (and (comp-mvar-p operand) (comp-mvar-slot operand))))
    (when (eq slot 'scratch) (setq slot (1- nelisp-comp-limple--locals)))
    (unless (and (natnump slot) (< slot nelisp-comp-limple--locals))
      (nelisp-comp-limple--error "Invalid LIMPLE frame slot"))
    (+ slot 1 nelisp-comp-limple--arity)))

(defun nelisp-comp-limple--value (operand)
  (if (and (comp-mvar-p operand) (comp-cstr-imm-vld-p operand))
      (nelisp-comp-limple--constant (comp-cstr-imm operand))
    (nelisp-comp-limple--local operand)))

(defun nelisp-comp-limple--label (label)
  (unless (and (symbolp label)
               (gethash label (comp-func-blocks nelisp-comp-limple--function)))
    (nelisp-comp-limple--error "LIMPLE branch to an undeclared block"))
  label)

(defun nelisp-comp-limple--call (form destination)
  (let ((callee (cadr form))
        (arguments (cddr form)))
    (unless (memq (car form) '(call callref))
      (nelisp-comp-limple--error "Direct LIMPLE calls are unsupported"))
    (unless (and (symbolp callee)
                 (not (memq callee nelisp-comp-limple--runtime-helpers)))
      (nelisp-comp-limple--error "LIMPLE call needs an unsupported runtime helper"))
    (let* ((dynamic (and (eq callee 'funcall) arguments))
           (primitive
            (when (and destination (not dynamic))
              (cond
               ((eql (length arguments)
                     (cadr (assq callee nelisp-eln-limple-code--fixnum-operations)))
                'fixnum)
               ((and (= (length arguments) 1)
                     (memq callee nelisp-eln-limple-code--list-operations))
                'list-op))))
           (target (cond (dynamic (nelisp-comp-limple--value (pop arguments)))
                         (primitive
                          (nelisp-comp-limple--relocation-root (cons 'primitive callee)))
                         (t (nelisp-comp-limple--constant callee)))))
      (setq nelisp-comp-limple--call-width
            (max nelisp-comp-limple--call-width (length arguments)))
      (let ((slots (mapcar #'nelisp-comp-limple--value arguments)))
        (pcase primitive
          ('fixnum (list 'fixnum callee destination target slots))
          ('list-op (list 'list-op callee destination target (car slots)))
          (_ (list 'invoke destination target slots)))))))

(defun nelisp-comp-limple--insn (instruction)
  (let ((nelisp-comp-limple--instruction instruction)
        (lower (cdr (assq (car instruction) nelisp-comp-backend--operator-lowerers))))
    (unless lower (nelisp-comp-limple--error "Unsupported LIMPLE instruction"))
    (funcall lower instruction)))

(defun nelisp-comp-limple--ordinary-insn (instruction)
  (pcase instruction
      ('(inc-args) '(advance))
      (`(set-par-to-local ,dst ,index)
       (unless (and (natnump index) (< index nelisp-comp-limple--arity))
         (nelisp-comp-limple--error "Invalid LIMPLE parameter index"))
       (list 'move (nelisp-comp-limple--local dst) (1+ index)))
      (`(set-args-to-local ,dst)
       (list 'argument (nelisp-comp-limple--local dst)))
      (`(set-rest-args-to-local ,dst)
       (let ((slot (nelisp-comp-limple--local dst)))
         (if nelisp-comp-limple--rest
             (list 'rest slot)
           (list 'move slot (nelisp-comp-limple--constant nil)))))
      (`(setimm ,dst ,object)
       (list 'move (nelisp-comp-limple--local dst)
             (nelisp-comp-limple--constant object)))
      (`(set ,dst ,rhs)
       (let ((slot (nelisp-comp-limple--local dst)))
         (if (comp-mvar-p rhs)
             (list 'move slot (nelisp-comp-limple--value rhs))
           (nelisp-comp-limple--call rhs slot))))
      ('(call comp-maybe-gc-or-quit)
       (list 'poll (nelisp-comp-limple--relocation-root '(poll))
             (nelisp-comp-limple--constant 1)
             (nelisp-comp-limple--constant 'quit)
             (nelisp-comp-limple--constant nil)))
      (`(,(or 'call 'callref 'direct-call 'direct-callref) . ,_)
       (nelisp-comp-limple--call instruction nil))
      (`(jump ,label) (list 'jump (nelisp-comp-limple--label label)))
      (`(cond-jump ,left ,right ,yes ,no)
       (let ((yes (nelisp-comp-limple--label yes))
             (no (nelisp-comp-limple--label no)))
         (cond
          ((and (comp-cstr-imm-vld-p right) (null (comp-cstr-imm right)))
           (list 'branch-nil (nelisp-comp-limple--value left) yes no))
          ((and (comp-cstr-imm-vld-p left) (null (comp-cstr-imm left)))
           (list 'branch-nil (nelisp-comp-limple--value right) yes no))
          (t
           (setq nelisp-comp-limple--call-width (max 2 nelisp-comp-limple--call-width))
           (list 'branch-eq (nelisp-comp-limple--relocation-root '(branch-eq))
                 (nelisp-comp-limple--value left) (nelisp-comp-limple--value right)
                 yes no)))))
      (`(cond-jump-narg-leq ,count ,yes ,no)
       (unless (and (natnump count) (< count nelisp-comp-limple--arity))
         (nelisp-comp-limple--error "Invalid LIMPLE nargs comparison"))
       (list 'branch-nargs count (nelisp-comp-limple--label yes)
             (nelisp-comp-limple--label no)))
      (`(return ,value) (list 'return (nelisp-comp-limple--value value)))
      ('(unreachable) (list 'return (nelisp-comp-limple--constant nil)))
      (`(,(or 'comment 'assume 'phi) . ,_) nil)
      (_ (nelisp-comp-limple--error "Unsupported LIMPLE instruction"))))

(defun nelisp-comp-limple--block (label block)
  (let ((nelisp-comp-limple--block label)
        (instructions (delq nil (mapcar #'nelisp-comp-limple--insn
                                         (comp-block-insns block)))))
    (unless (nelisp-eln-limple-code-terminator-p (caar (last instructions)))
      (nelisp-comp-limple--error "LIMPLE block has no terminating edge"))
    (cons label instructions)))

(defun nelisp-comp-limple--function (function)
  (let ((nelisp-comp-limple--function function)
        (nelisp-comp-limple--block 'entry)
        (nelisp-comp-limple--instruction nil))
    (unless (comp-func-l-p function)
      (nelisp-comp-limple--error "Dynamic LIMPLE function is unsupported"))
    (when (and (comp-func-has-non-local function)
               (not (cl-every
                     (lambda (op) (assq op nelisp-comp-backend--operator-lowerers))
                     '(push-handler pop-handler fetch-handler))))
      (nelisp-comp-limple--error "LIMPLE function needs nonlocal exit handlers"))
    (let* ((args (comp-func-l-args function))
           (minimum (comp-args-base-min args))
           (nargs (comp-nargs-p args))
           (rest (and nargs (comp-nargs-rest args)))
           (nelisp-comp-limple--rest rest)
           (nonrest (if nargs (comp-nargs-nonrest args) (comp-args-max args)))
           (nelisp-comp-limple--arity (+ nonrest (if rest 1 0)))
           (nelisp-comp-limple--locals (1+ (comp-func-frame-size function)))
           (nelisp-comp-limple--constants (make-hash-table :test 'equal))
           (nelisp-comp-limple--relocations nil)
           (nelisp-comp-limple--call-width 0)
           (blocks (comp-func-blocks function))
           (entry (gethash 'entry blocks))
           body)
      (unless entry (nelisp-comp-limple--error "Missing LIMPLE entry block"))
      (push (nelisp-comp-limple--block 'entry entry) body)
      (maphash (lambda (label block)
                 (unless (eq label 'entry)
                   (push (nelisp-comp-limple--block label block) body)))
               blocks)
      (let* ((call (+ 1 nelisp-comp-limple--arity nelisp-comp-limple--locals
                      (hash-table-count nelisp-comp-limple--constants)))
             (result (+ call 1 nelisp-comp-limple--call-width))
             (count (+ result 4)))
        (unless (< count 256)
          (nelisp-comp-limple--error "LIMPLE frame exceeds native root capacity"))
        (list :export (comp-func-c-name function)
              :minimum minimum :maximum (if rest -1 nonrest)
              :arity nelisp-comp-limple--arity :nargs nargs :rest rest
              :call call :result result :count count
              :relocations (nreverse nelisp-comp-limple--relocations)
              :blocks (nreverse body))))))

(defun nelisp-comp-limple-unit (context)
  "Return the machine lowering input for every function in finalized CONTEXT."
  (let ((nelisp-comp-limple--context context)
        functions)
    (when (comp-ctxt-with-late-load context)
      (signal 'native-ice '("LIMPLE late-load entries are unsupported")))
    (maphash (lambda (_export function)
               (push (nelisp-comp-limple--function function) functions))
             (comp-ctxt-funcs-h context))
    (list :functions (nreverse functions)
          :persistent (vconcat (comp-data-container-l (comp-ctxt-d-default context)))
          :ephemeral (vconcat (comp-data-container-l (comp-ctxt-d-ephemeral context)))
          :docs (comp-ctxt-function-docs context)
          :quality (list (cons 'native-comp-speed (comp-ctxt-speed context))
                         (cons 'native-comp-debug (comp-ctxt-debug context))))))

(provide 'nelisp-comp-limple)
