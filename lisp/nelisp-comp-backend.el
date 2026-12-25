;;; nelisp-comp-backend.el --- Lower finalized GNU LIMPLE units -*- lexical-binding: t; -*-

(require 'comp)
(require 'nelisp-eln-emitter)
(require 'nelisp-comp-limple)
(require 'nelisp-eln-limple-code)
(require 'nelisp-eln-limple-handlers)
(require 'nelisp-comp-handler-lowering)

;; Owned by emacs-parity-core-vars.el.
(defvar nelisp--eln-abi-hash)

(defvar nelisp-comp-backend--operator-lowerers nil)
(nelisp-comp-handler-lowering-register)

;; Each (OPERATOR . LOWERER) calls LOWERER with the complete source
;; instruction, including OPERATOR. LOWERER returns one machine-plan
;; instruction, or nil for an annotation. The function, block and frame
;; bindings in nelisp-comp-limple.el are active. Use its value, local and
;; label helpers to resolve operands. A new plan instruction also needs a
;; matching validator and encoder in nelisp-eln-limple-code--extensions.
(dolist (operator '(setimm set call callref direct-call direct-callref
                    jump cond-jump cond-jump-narg-leq return unreachable
                    set-par-to-local set-args-to-local set-rest-args-to-local
                    inc-args comment assume phi))
  (unless (assq operator nelisp-comp-backend--operator-lowerers)
    (push (cons operator #'nelisp-comp-limple--ordinary-insn)
          nelisp-comp-backend--operator-lowerers)))

(defun nelisp-comp-backend--instructions (block)
  "Return instructions in BLOCK, omitting analysis annotations."
  (cl-remove-if (lambda (insn) (memq (car insn) '(comment assume)))
                (comp-block-insns block)))

(defun nelisp-comp-backend--slot-p (operand slot)
  (and (comp-mvar-p operand) (eql (comp-mvar-slot operand) slot)))

(defun nelisp-comp-backend--immediate-p (operand value)
  (and (comp-mvar-p operand)
       (comp-cstr-imm-vld-p operand)
       (equal (comp-cstr-imm operand) value)))

(defun nelisp-comp-backend--reject (function block instructions)
  (signal 'native-ice
          (list "Unsupported LIMPLE for the ELN leaf emitter"
                function block instructions)))

(defun nelisp-comp-backend--leaf-ir (function arity)
  "Lower FUNCTION's fixed-arity constant LIMPLE to emitter IR."
  (let* ((name (comp-func-name function))
         (blocks (comp-func-blocks function))
         (entry (gethash 'entry blocks))
         (prologue (and entry (nelisp-comp-backend--instructions entry)))
         (jump (car (last prologue)))
         (label (cadr jump))
         (block (gethash label blocks))
         (body (and block (nelisp-comp-backend--instructions block))))
    (unless (and (= (hash-table-count blocks) 2)
                 (equal jump (list 'jump label))
                 (not (eq label 'entry)) block)
      (nelisp-comp-backend--reject name 'entry prologue))
    (pcase (list arity (butlast prologue) body)
      (`(0 nil ((setimm ,dst ,value) (return ,result)))
       (unless (and (integerp value) (<= 0 value #x1fffffff)
                    (nelisp-comp-backend--slot-p dst 0)
                    (nelisp-comp-backend--slot-p result 0))
         (nelisp-comp-backend--reject name label body))
       (vector 'defun :name name :params nil :body (vector 'imm :value value)))
      (_ (nelisp-comp-backend--reject name label body)))))

(defun nelisp-comp-backend--unit-ir (context)
  "Validate CONTEXT against the emitter's one-definition registration unit."
  (unless (and (comp-ctxt-p context)
               (= (hash-table-count (comp-ctxt-funcs-h context)) 2)
               (let ((docs (comp-ctxt-function-docs context)))
                 (and (vectorp docs) (= (length docs) 1)
                      (or (null (aref docs 0)) (stringp (aref docs 0))))))
    (nelisp-comp-backend--reject 'comp-ctxt nil nil))
  (let* ((functions (comp-ctxt-funcs-h context))
         (top (gethash "top_level_run" functions))
         (blocks (and top (comp-func-blocks top)))
         (entry (and blocks (gethash 'entry blocks)))
         (instructions (and entry (nelisp-comp-backend--instructions entry))))
    (pcase instructions
      (`((set-par-to-local ,incoming 0)
         (set ,dst (call comp--register-subr
                         ,name ,export ,min ,max ,_type ,rest ,unit))
         (return ,result))
       (let* ((symbol (and (comp-cstr-imm-vld-p name) (comp-cstr-imm name)))
              (c-name (and (comp-cstr-imm-vld-p export) (comp-cstr-imm export)))
              (arity (and (comp-cstr-imm-vld-p min) (comp-cstr-imm min)))
              (function (gethash c-name functions))
              (args (and (comp-func-l-p function) (comp-func-l-args function))))
         (unless (and (= (hash-table-count blocks) 1)
                      args (symbolp symbol) symbol
                      (eq symbol (comp-func-name function))
                      (equal c-name
                             (condition-case nil
                                 (nelisp-eln-emitter--symbol-name symbol)
                               (error nil)))
                      (memq arity '(0 1)) (comp-args-p args)
                      (eql arity (comp-args-min args)) (eql arity (comp-args-max args))
                      (not (comp-func-has-non-local function))
                      (nelisp-comp-backend--immediate-p max arity)
                      (nelisp-comp-backend--immediate-p rest '(0 nil nil))
                      (nelisp-comp-backend--slot-p incoming 0)
                      (nelisp-comp-backend--slot-p unit 0)
                      (nelisp-comp-backend--slot-p dst 1)
                      (nelisp-comp-backend--slot-p result 1))
           (nelisp-comp-backend--reject 'top-level-run 'entry instructions))
         (nelisp-comp-backend--leaf-ir function arity)))
      (_ (nelisp-comp-backend--reject 'top-level-run 'entry instructions)))))

(defun nelisp-comp-backend--write-limple (context filename)
  (let* ((unit (nelisp-comp-limple-unit context))
         (plans (plist-get unit :functions))
         (data (plist-get unit :persistent))
         (ephemeral (plist-get unit :ephemeral))
         (offset 0)
         (print-circle t)
         (print-gensym t)
         (print-escape-newlines t)
         (print-level nil)
         (print-length nil)
         cells)
    (dolist (entry `((d_reloc . ,(max 8 (* 8 (length data))))
                     (d_reloc_eph . ,(max 8 (* 8 (length ephemeral))))
                     (current_thread_reloc . 8)
                     (f_symbols_with_pos_enabled_reloc . 8)
                     (freloc_link_table . 8)
                     (comp_unit . 8)))
      (push (list (car entry) offset (cdr entry)) cells)
      (setq offset (+ offset (cdr entry))))
    (nelisp-eln-emitter--write-unit
     filename (mapcar #'nelisp-eln-limple-code-function plans)
     (list (list "freloc_hash_blob" nelisp--eln-abi-hash)
           (list "text_data_reloc_blob" data)
           (list "text_data_reloc_eph_blob" ephemeral)
           (list "text_optim_qly_blob" (plist-get unit :quality))
           (list "text_data_fdoc_blob" (plist-get unit :docs))
           (list "nelisp_limple_functions_blob" plans))
     (nreverse cells))))

(defun nelisp-comp-backend-write (context filename)
  "Emit CONTEXT as an ELF native unit and atomically replace FILENAME."
  (let* ((leaf (condition-case nil (nelisp-comp-backend--unit-ir context)
                 (native-ice nil)))
         (directory (make-temp-file
                     (expand-file-name ".nelisp-comp-" (file-name-directory filename))
                     t))
         (temporary (expand-file-name "unit.eln" directory)))
    (unwind-protect
        (progn
          (if leaf
              (nelisp-eln-emitter-write-ir leaf temporary
                                           (nelisp-eln-emitter--nelisp-profile)
                                           (comp-ctxt-function-docs context))
            (nelisp-comp-backend--write-limple context temporary))
          (comp-delete-or-replace-file filename temporary)
          filename)
      (ignore-errors (delete-directory directory t)))))

(provide 'nelisp-comp-backend)
