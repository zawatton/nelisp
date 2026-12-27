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
(defvar nelisp-comp-limple--handler-continuations)
(defvar nelisp-comp-limple--helper-lowerers nil)
(declare-function nelisp-comp-handler-lowering-stack-maps
  "nelisp-comp-handler-lowering" (blocks operand-slot))
(declare-function nelisp-eln-limple-handlers-layout
  "nelisp-eln-limple-handlers" (plan))
(declare-function nelisp-eln-registration--limple-native-set-p
  "nelisp-eln-registration" ())
(defvar nelisp-comp-limple--unit-targets)
(defvar nelisp-comp-limple--subr-targets)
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

(defun nelisp-comp-limple--arguments (callee arguments)
  (if (and (eq callee 'make-closure) arguments
           (comp-cstr-imm-vld-p (car arguments))
           (byte-code-function-p (comp-cstr-imm (car arguments))))
      (let* ((object (comp-cstr-imm (car arguments)))
             (index (gethash object (comp-data-container-idx
                                     (comp-ctxt-d-default nelisp-comp-limple--context)))))
        (unless (natnump index)
          (nelisp-comp-limple--error "Missing bytecode closure prototype"))
        (cons (nelisp-comp-limple--relocation-root (cons 'closure-prototype index))
              (mapcar #'nelisp-comp-limple--value (cdr arguments))))
    (mapcar #'nelisp-comp-limple--value arguments)))

(defun nelisp-comp-limple--label (label)
  (unless (and (symbolp label)
               (gethash label (comp-func-blocks nelisp-comp-limple--function)))
    (nelisp-comp-limple--error "LIMPLE branch to an undeclared block"))
  label)

(defun nelisp-comp-limple--call (form destination)
  (let ((lower (cdr (assq (cadr form) nelisp-comp-limple--helper-lowerers))))
    (cond
     (lower (funcall lower form destination))
     ((eq (cadr form) 'set_internal)
      (unless (and (null destination) (= (length form) 4))
        (nelisp-comp-limple--error "Invalid set_internal call"))
      (setq nelisp-comp-limple--call-width (max 2 nelisp-comp-limple--call-width))
      (let ((fallback (nelisp-comp-limple--relocation-root '(set-internal)))
            (args (mapcar #'nelisp-comp-limple--value (cddr form))))
        (if (and (subr-primitive-p (symbol-function 'set))
                 ;; The first unit of a session is compiled before anything has
                 ;; loaded native code: without this it kept the slow setter.
                 (require 'nelisp-eln-registration nil t)
                 (fboundp 'nelisp-eln-registration--limple-native-set-p)
                 (nelisp-eln-registration--limple-native-set-p))
            (let ((index (or (gethash 'set nelisp-comp-limple--subr-targets)
                             (puthash 'set
                                      (hash-table-count nelisp-comp-limple--subr-targets)
                                      nelisp-comp-limple--subr-targets))))
              (list 'invoke-subr nil fallback args index 'set-internal))
          (list 'invoke nil fallback args))))
     (t (nelisp-comp-limple--ordinary-call form destination)))))

(defun nelisp-comp-limple--ordinary-call (form destination)
  (let* ((direct (memq (car form) '(direct-call direct-callref)))
         (callee (cadr form))
         (arguments (cddr form))
         (dynamic (and (eq callee 'funcall) (pop arguments)))
         (function (and direct (gethash callee (comp-ctxt-funcs-h nelisp-comp-limple--context))))
         (anonymous (and function (null (comp-func-name function))
                         (comp-func-byte-func function)))
         (name (cond
                (direct (car (rassoc callee nelisp-comp-limple--unit-targets)))
                ((and (comp-mvar-p dynamic) (comp-cstr-imm-vld-p dynamic))
                 (comp-cstr-imm dynamic))
                (dynamic nil)
                (t callee)))
         (unit-target (and name (cl-position name nelisp-comp-limple--unit-targets
                                             :key #'car))))
    (when (and direct (null unit-target) (null anonymous))
      (nelisp-comp-limple--error "Direct call has no unique named definition"))
    (when (and (eq (car form) 'direct-call) (not anonymous))
      (let ((args (and (comp-func-l-p function) (comp-func-l-args function))))
        ;; GNU pads this form to the callee's maximum. Without the original
        ;; argc, a rebound callee could receive arguments absent at the site.
        (unless (and (comp-args-p args) (= (comp-args-min args) (comp-args-max args)))
          (nelisp-comp-limple--error "Optional direct call has lost the original argument count"))))
    (unless (and (symbolp callee)
                 (not (memq callee nelisp-comp-limple--runtime-helpers)))
      (unless (and direct (or unit-target anonymous))
        (nelisp-comp-limple--error "LIMPLE call needs an unsupported runtime helper")))
    (let* ((primitive
            (when (and destination (not dynamic) (not unit-target))
              (cond
               ((eql (length arguments)
                     (cadr (assq callee nelisp-eln-limple-code--fixnum-operations)))
                'fixnum)
               ((and (= (length arguments) 1)
                     (memq callee nelisp-eln-limple-code--list-operations))
                'list-op))))
           (subr
            (when (and (not unit-target) (not primitive)
                       name (symbolp name) (<= (length arguments) 7)
                       (subr-primitive-p (symbol-function name)))
              (or (gethash name nelisp-comp-limple--subr-targets)
                  (puthash name (hash-table-count nelisp-comp-limple--subr-targets)
                           nelisp-comp-limple--subr-targets))))
           (target (cond (anonymous (nelisp-comp-limple--constant anonymous))
                         ((or unit-target subr)
                          (nelisp-comp-limple--relocation-root (cons 'literal name)))
                         (dynamic (nelisp-comp-limple--value dynamic))
                         (primitive
                          (nelisp-comp-limple--relocation-root (cons 'primitive callee)))
                         (t (nelisp-comp-limple--constant callee)))))
      (setq nelisp-comp-limple--call-width
            (max nelisp-comp-limple--call-width (length arguments)))
      (let ((slots (nelisp-comp-limple--arguments callee arguments)))
        (pcase primitive
          ('fixnum (list 'fixnum callee destination target slots))
          ('list-op (list 'list-op callee destination target (car slots)))
          (_ (cond (unit-target (list 'invoke-unit destination target slots unit-target))
                   (subr (list 'invoke-subr destination target slots subr))
                   (t (list 'invoke destination target slots)))))))))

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
       (list (if (comp-func-has-non-local nelisp-comp-limple--function) 'poll 'poll-quiet)
             (nelisp-comp-limple--relocation-root '(poll))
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
           (nelisp-comp-limple--handler-continuations
            (when (comp-func-has-non-local function)
              (cdr (nelisp-comp-handler-lowering-stack-maps
                    blocks (lambda (arg)
                             (and (comp-mvar-p arg)
                                  (not (comp-cstr-imm-vld-p arg))
                                  (comp-mvar-slot arg)))))))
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
        (nelisp-eln-limple-handlers-layout
         (list :export (comp-func-c-name function)
              :minimum minimum :maximum (if rest -1 nonrest)
              :arity nelisp-comp-limple--arity :nargs nargs :rest rest
              :call call :result result :count count
              :wide-moves t
              :direct-entry (and (rassoc (comp-func-c-name function)
                                          nelisp-comp-limple--unit-targets) t)
              :relocations (nreverse nelisp-comp-limple--relocations)
              :blocks (nreverse body)))))))

(defun nelisp-comp-limple--top-operand-p (operand)
  (and (comp-mvar-p operand)
       (or (comp-cstr-imm-vld-p operand) (eql (comp-mvar-slot operand) 0))))

(defun nelisp-comp-limple--top-plans (function)
  ;; GNU's top-level runner has one linear block of independent calls.
  ;; Every chunk gets the same compilation unit argument. The unit owns
  ;; both relocation vectors through the last chunk, even during GC.
  (let* ((blocks (comp-func-blocks function))
         (entry (gethash 'entry blocks))
         (insns (and entry (cl-remove-if
                            (lambda (insn) (memq (car insn) '(comment assume)))
                            (comp-block-insns entry)))))
    (if (or (<= (length insns) 26)
            (/= (hash-table-count blocks) 1)
            (not (and (eq (caar insns) 'set-par-to-local)
                      (eql (comp-mvar-slot (cadar insns)) 0)
                      (eql (caddar insns) 0)))
            (not (eq (car (car (last insns))) 'return))
            (not (cl-every
                  (lambda (insn)
                    (let ((call (if (eq (car insn) 'set) (nth 2 insn) insn)))
                      (and (memq (car call) '(call callref))
                           (cl-every #'nelisp-comp-limple--top-operand-p (cddr call))
                           (or (not (eq (car insn) 'set))
                               (not (eql (comp-mvar-slot (cadr insn)) 0))))))
                  (butlast (cdr insns)))))
        (list (nelisp-comp-limple--function function))
      (let ((effects (butlast (cdr insns)))
            (result (list 'return (cadar insns)))
            (index 0) plans)
        (while effects
          (let* ((n (min 24 (length effects)))
                 (chunk (copy-comp-func-l function))
                 (body (make--comp-block-lap -1 0 'entry))
                 (name (if (zerop index) "top_level_run"
                         (format "top_level_run_chunk_%d" index))))
            (setf (comp-func-c-name chunk) name
                  (comp-func-blocks chunk) (make-hash-table :test 'eq)
                  (comp-block-insns body)
                  (append (list (car insns)) (cl-subseq effects 0 n)
                          (list result)))
            (puthash 'entry body (comp-func-blocks chunk))
            (push (nelisp-comp-limple--function chunk) plans)
            (setq effects (nthcdr n effects) index (1+ index))))
        (setq plans (nreverse plans))
        (setcdr (last (car plans))
                (list :top-chunks (mapcar (lambda (plan) (plist-get plan :export))
                                         (cdr plans))))
        plans))))

(defun nelisp-comp-limple-unit (context)
  "Return the machine lowering input for every function in finalized CONTEXT."
  (let ((nelisp-comp-limple--context context)
        (nelisp-comp-limple--unit-targets nil)
        (nelisp-comp-limple--subr-targets (make-hash-table :test 'eq))
        (names (make-hash-table :test 'eq))
        functions)
    (when (comp-ctxt-with-late-load context)
      (signal 'native-ice '("LIMPLE late-load entries are unsupported")))
    (maphash (lambda (export function)
               (let ((name (comp-func-name function)))
                 (when (and name (symbolp name)
                            (eq name (intern-soft (symbol-name name)))
                            (not (member export '("top_level_run" "late_top_level_run"))))
                   (puthash name (if (gethash name names) t export) names))))
             (comp-ctxt-funcs-h context))
    (maphash (lambda (name export)
               (when (stringp export)
                 (push (cons name export) nelisp-comp-limple--unit-targets)))
             names)
    (maphash (lambda (export function)
               (if (equal export "top_level_run")
                   (setq functions (nconc (nelisp-comp-limple--top-plans function) functions))
                 (push (nelisp-comp-limple--function function) functions)))
             (comp-ctxt-funcs-h context))
    (let ((top (cl-find "top_level_run" functions :key (lambda (plan) (plist-get plan :export))
                        :test #'equal))
          (subrs (make-vector (hash-table-count nelisp-comp-limple--subr-targets) nil)))
      (maphash (lambda (name index) (aset subrs index name)) nelisp-comp-limple--subr-targets)
      (when top
        (setcdr (last top) (list :unit-targets nelisp-comp-limple--unit-targets
                                 :subr-targets subrs))))
    (list :functions (nreverse functions)
          :persistent (vconcat (comp-data-container-l (comp-ctxt-d-default context)))
          :ephemeral (vconcat (comp-data-container-l (comp-ctxt-d-ephemeral context)))
          :docs (comp-ctxt-function-docs context)
          :quality (list (cons 'native-comp-speed (comp-ctxt-speed context))
                         (cons 'native-comp-debug (comp-ctxt-debug context))))))

(provide 'nelisp-comp-limple)
