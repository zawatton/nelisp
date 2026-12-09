;;; comp-limple-census.el --- Inspect finalized GNU compiler input -*- lexical-binding: t; -*-

;; Load in a reinitialized NeLisp runtime.  For each input, use a fresh
;; process with private HOME, user-emacs-directory and native-comp-eln-load-path.
;; Call (nelisp-comp-census FILE) with the absolute GNU source pathname.

(require 'nelisp-comp)

(defconst nelisp-comp-census--calls '(call callref direct-call direct-callref))

(defun nelisp-comp-census--operand (operand)
  (if (comp-mvar-p operand)
      (let* ((slot (comp-mvar-slot operand))
             (location (cond ((integerp slot) 'frame)
                             (slot slot)
                             (t 'no-slot))))
        (if (comp-cstr-imm-vld-p operand)
            (list 'known (type-of (comp-cstr-imm operand)) location)
          (list 'slot location)))
    (type-of operand)))

(defun nelisp-comp-census--shape (function)
  (let ((args (and (comp-func-l-p function) (comp-func-l-args function))))
    (cond ((comp-func-d-p function) 'dynamic)
          ((comp-nargs-p args)
           (if (comp-nargs-rest args) 'nargs-rest 'nargs-optional))
          ((= (comp-args-min args) (comp-args-max args)) 'fixed)
          (t 'optional))))

(defun nelisp-comp-census--call (insn)
  (cond ((memq (car insn) nelisp-comp-census--calls) insn)
        ((and (eq (car insn) 'set)
              (consp (nth 2 insn))
              (memq (car (nth 2 insn)) nelisp-comp-census--calls))
         (nth 2 insn))))

(defun nelisp-comp-census--call-detail (call)
  (let ((argument (nth 2 call)))
    (when (and (comp-mvar-p argument) (comp-cstr-imm-vld-p argument))
      (let ((value (comp-cstr-imm argument)))
        (pcase (cadr call)
          ((or 'funcall 'apply) (and (symbolp value) value))
          ('eval (car-safe value)))))))

(defun nelisp-comp-census--capture (_filename)
  (maphash
   (lambda (export function)
     (prin1 (list 'function export (comp-func-name function)
                  (nelisp-comp-census--shape function)
                  (comp-func-has-non-local function)))
     (terpri)
     (maphash (lambda (_label block)
                (dolist (insn (comp-block-insns block))
                  (let ((call (nelisp-comp-census--call insn)))
                    (prin1
                     (list 'insn (car insn) (car call) (cadr call)
                           (nelisp-comp-census--call-detail call)
                           (mapcar #'nelisp-comp-census--operand
                                   (if (and call (eq (car insn) 'set))
                                       (cons (nth 1 insn) (cddr call))
                                     (cdr (or call insn))))))
                    (terpri))))
              (comp-func-blocks function)))
   (comp-ctxt-funcs-h comp-ctxt))
  (throw 'nelisp-comp-census 'finished))

(defun nelisp-comp-census (file)
  "Print the finalized functions, instructions and operand kinds for FILE."
  (let ((comp-running-batch-compilation t)
        (output (expand-file-name "census.eln" (car native-comp-eln-load-path))))
    ;; Stop at the backend hook even when production availability is nil.
    (cl-letf (((symbol-function 'comp-ensure-native-compiler) #'ignore)
              ((symbol-function 'comp--compile-ctxt-to-file0)
               #'nelisp-comp-census--capture))
      (catch 'nelisp-comp-census
        (native-compile file output)))))
