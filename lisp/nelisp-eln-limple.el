;;; nelisp-eln-limple.el --- Load NeLisp's rooted ELN units -*- lexical-binding: t; -*-

(require 'nelisp-eln-registration)
(require 'nelisp-eln-limple-code)
(require 'nelisp-native-load)
(require 'nelisp-native-poll)

(defvar nelisp-eln-limple--loading-unit nil)
(defvar nelisp-eln-limple--documentation (make-hash-table :test 'eq :weakness 'key))
(defvar nelisp--command-implementation-specs)
(defvar nelisp--stdlib-safe-list-accessors)

(defun nelisp-eln-limple--subr-documentation (original function)
  (let ((doc (gethash function nelisp-eln-limple--documentation t)))
    (if (eq doc t) (funcall original function) doc)))

(advice-add 'internal-subr-documentation :around
            #'nelisp-eln-limple--subr-documentation)

(cl-defstruct (nelisp-eln-limple--unit (:constructor nelisp-eln-limple--make-unit))
  handle persistent ephemeral docs plans lambdas imports guards)

(defun nelisp-eln-limple--entry (handle plan link)
  (let* ((entry (nelisp-eln-limple-code-function plan))
         (name (car entry))
         (cap (nelisp-eln-system-loader-function-capability handle name))
         (data (cadr entry))
         (address (nth 3 cap))
         (live (nelisp-eln-system-loader-read-root-function-bytes
                handle name 0 (length data))))
    (dolist (reloc (nth 2 entry))
      (let* ((offset (plist-get reloc :offset))
             (disp (- link address offset 4))
             (patch (nelisp-asm-x86_64--imm32-bytes disp)))
        (unless (and (eq (plist-get reloc :type) 'pc32)
                     (equal (plist-get reloc :symbol) "freloc_link_table")
                     (= (plist-get reloc :addend) -4)
                     (<= (- (ash 1 31)) disp (1- (ash 1 31))))
          (error "ELN LIMPLE: invalid import relocation in %s" name))
        (dotimes (byte 4)
          (aset data (+ offset byte) (aref patch byte)))))
    (unless (and (= (length data) (nth 6 cap)) (equal data live))
      (error "ELN LIMPLE: machine code differs from the checked plan for %s" name))
    address))

(defun nelisp-eln-limple--constant (unit binding)
  (pcase binding
    ('(poll) nil)
    ;; LIMPLE's comparison edge is independent of the public function cell.
    ('(branch-eq) '(builtin eq))
    (`(primitive . ,name)
     (unless (memq name nelisp-eln-limple-code--guarded-operations)
       (error "ELN LIMPLE: invalid primitive relocation"))
     name)
    (`(literal . ,value)
     (unless (or (symbolp value) (fixnump value))
       (error "ELN LIMPLE: invalid literal relocation"))
     value)
    (`(persistent . ,index) (aref (nelisp-eln-limple--unit-persistent unit) index))
    (`(ephemeral . ,index) (aref (nelisp-eln-limple--unit-ephemeral unit) index))
    (_ (error "ELN LIMPLE: invalid constant relocation"))))

(defun nelisp-eln-limple--primitive-definition-p (name definition)
  (or (and (subr-primitive-p definition)
           (equal (symbol-name name) (subr-name definition)))
      (and (memq name '(car-safe cdr-safe))
           (boundp 'nelisp--stdlib-safe-list-accessors)
           (eq definition
               (nth (if (eq name 'car-safe) 0 1) nelisp--stdlib-safe-list-accessors)))))

(defun nelisp-eln-limple--function-cells (names table)
  "Install live function cell guards for NAMES in TABLE and return their roots."
  ;; The canonical WORDs of these symbols are held in a Lisp vector, which
  ;; the unit retains. The second half roots the captured function WORDs
  ;; themselves, including a primitive whose public value is a projection.
  (let* ((count (length names))
         (roots (vconcat names (make-vector count nil)))
         (env (nelisp--native-env))
         (begin (nelisp-native-load--symbol-addr "nl_root_pin_begin_v2"))
         (reserve (nelisp-native-load--symbol-addr "nl_root_pin_reserve_v2"))
         (end (nelisp-native-load--symbol-addr "nl_root_pin_end_v2"))
         (ticket (ptr-call begin env 0 0 0 0 0)))
    (when (> ticket 0)
      (unwind-protect
          (let ((slot (ptr-call reserve env ticket 0 0 0 0)))
            (when (and (> slot 0)
                       (= (nelisp--native-pin-copy-v2 env ticket 0 roots) slot)
                       (= (ptr-read-u64 slot 0) 8))
              ;; Doc 226 D9: canonical symbol WORD = address + 6,
              ;; and its function cell is at object offset 24.
              (let ((words (+ (ptr-read-u64 slot 8) 8)))
                (cl-loop for name in names for i from 0
                         for definition = (symbol-function name)
                         for symbol = (ptr-read-u64 words (* i 8))
                         when (and (nelisp-eln-limple--primitive-definition-p name definition)
                                   (= (logand symbol 7) 6)
                                   (= (logand (ptr-read-u64 (- symbol 6) 0) 63) 4))
                         do (let* ((cell (+ (- symbol 6) 24))
                                   (value (ptr-read-u64 cell 0)))
                              (ptr-write-u64 words (* (+ count i) 8) value)
                              (ptr-write-u64 table (+ (* i 16) 8) value)
                              (ptr-write-u64 table (* i 16) cell))))))
        (unless (= (ptr-call end env ticket 0 0 0 0) 1)
          (error "ELN LIMPLE: lost function cell guard roots"))))
    roots))

(defun nelisp-eln-limple--initializers (unit plan)
  (let ((seen (make-hash-table :test 'eql))
        initializers)
    (unless (proper-list-p (plist-get plan :relocations))
      (error "ELN LIMPLE: invalid relocation list"))
    (dolist (reloc (plist-get plan :relocations))
      (let ((slot (car reloc))
            (binding (cdr reloc)))
        (unless (and (fixnump slot)
                     (< (plist-get plan :arity) slot (plist-get plan :call))
                     (not (gethash slot seen))
                     (or (not (eq (car binding) 'ephemeral))
                         (member (plist-get plan :export)
                                 '("top_level_run" "late_top_level_run"))))
          (error "ELN LIMPLE: invalid relocation root slot"))
        (puthash slot t seen)
        (let ((value (nelisp-eln-limple--constant unit binding)))
          (push (pcase (car binding)
                  ('persistent (vector slot 1 (cdr binding)))
                  ('poll (vector slot 2 (nelisp-native-poll-state)))
                  (_ (vector slot 0 value)))
                initializers))))
    (vconcat (nreverse initializers))))

(defun nelisp-eln-limple--subr (unit export name min max rest)
  (let* ((entry (gethash export (nelisp-eln-limple--unit-plans unit)))
         (plan (car entry))
         (plan-max (plist-get plan :maximum))
         (result (plist-get plan :result)))
    (unless (and entry (symbolp name)
                 (eql min (plist-get plan :minimum))
                 (eql max (if (= plan-max -1) 'many plan-max))
                 (proper-list-p rest) (= (length rest) 3))
      (error "ELN LIMPLE: registration disagrees with %s" export))
    (let* ((descriptor (vector (cadr entry) min plan-max (plist-get plan :arity)
                               (plist-get plan :count)
                               (nelisp-eln-limple--initializers unit plan)
                               (nelisp-eln-limple--unit-persistent unit)
                               (1+ result) unit))
           (function
            (nelisp--native-subr-create
             (if (plist-get plan :nargs) (vconcat descriptor [nil t]) descriptor)
             name (nelisp-eln-system-loader-module-id
                   (nelisp-eln-limple--unit-handle unit)) t)))
      (when (nth 1 rest)
        (unless nelisp--command-implementation-specs
          (setq nelisp--command-implementation-specs
                (make-hash-table :test 'eq :weakness 'key)))
        (puthash function (nth 1 rest) nelisp--command-implementation-specs))
      (when (natnump (car rest))
        (puthash function (aref (nelisp-eln-limple--unit-docs unit) (car rest))
                 nelisp-eln-limple--documentation))
      function)))

(defun nelisp-eln-limple-register-subr (name export min max _type rest unit)
  (unless (and (eq unit nelisp-eln-limple--loading-unit)
               (not (member export '("top_level_run" "late_top_level_run"))))
    (error "ELN LIMPLE: invalid registration owner"))
  (let ((function (nelisp-eln-limple--subr unit export name min max rest)))
    (defalias name function)
    (put name 'interactive-form (nth 1 rest))
    (put name 'command-modes (nth 2 rest))
    function))

(defun nelisp-eln-limple-register-lambda (index export _min _max _type _rest unit)
  (unless (eq unit nelisp-eln-limple--loading-unit)
    (error "ELN LIMPLE: invalid lambda owner"))
  (let* ((lambdas (nelisp-eln-limple--unit-lambdas unit))
         (entry (gethash index lambdas)))
    (when entry
      (unless (equal export (car entry))
        (error "ELN LIMPLE: invalid lambda export"))
      (remhash index lambdas)
      (cdr entry))))

(defun nelisp-eln-limple--prepare-lambdas (unit top)
  ;; Top-level root slots take their relocation values when entering the
  ;; machine function. Install lambda objects first so references to those
  ;; persistent cells in later top-level calls see the registered functions.
  (let ((relocs (plist-get top :relocations))
        (data (nelisp-eln-limple--unit-persistent unit))
        (lambdas (nelisp-eln-limple--unit-lambdas unit)))
    (dolist (block (plist-get top :blocks))
      (dolist (insn (cdr block))
        (when (and (eq (car insn) 'invoke)
                   (let ((binding (assq (nth 2 insn) relocs)))
                     (and binding
                          (eq 'comp--register-lambda
                              (nelisp-eln-limple--constant unit (cdr binding))))))
          (let* ((args (mapcar (lambda (slot)
                                 (nelisp-eln-limple--constant
                                  unit (cdr (assq slot relocs))))
                               (butlast (nth 3 insn))))
                 (index (nth 0 args))
                 (export (nth 1 args))
                 (rest (nth 4 args)))
            (unless (and (= (length args) 5) (natnump index) (< index (length data))
                         (not (gethash index lambdas)) (stringp export)
                         (not (member export '("top_level_run" "late_top_level_run"))))
              (error "ELN LIMPLE: invalid lambda relocation"))
            (let ((function (nelisp-eln-limple--subr
                             unit export (make-symbol "anonymous-lambda")
                             (nth 2 args) (nth 3 args) rest)))
              (aset data index function)
              (puthash index (cons export function) lambdas))))))))

(defun nelisp-eln-limple-load (path)
  "Validate and execute PATH's NeLisp LIMPLE unit."
  (let ((handle (nelisp-eln-system-loader-open path))
        (entered nil))
    (unwind-protect
        (let* ((metadata
                (nelisp-eln-metadata-read-with-backend
                 handle #'nelisp-eln-system-loader-symbol-info
                 #'nelisp-eln-system-loader-read-root-object-bytes))
               (plans
                (nelisp-eln-metadata--read-static-object
                 handle nelisp-eln-registration-limple-plan-blob
                 (plist-get metadata :hash-dollar-marker)
                 #'nelisp-eln-system-loader-symbol-info
                 #'nelisp-eln-system-loader-read-root-object-bytes))
               (link (nelisp-eln-registration--writable-object
                      handle "freloc_link_table" 8))
               (unit (nelisp-eln-limple--make-unit
                      :handle handle :persistent (plist-get metadata :data-relocations)
                      :ephemeral (plist-get metadata :ephemeral-data-relocations)
                      :docs (plist-get metadata :function-docs)
                      :plans (make-hash-table :test 'equal)
                      :lambdas (make-hash-table :test 'eql)))
               (entries (nelisp-eln-limple--unit-plans unit)))
          (unless (and (proper-list-p plans) (<= 1 (length plans) 4096))
            (error "ELN LIMPLE: invalid function table"))
          (dolist (plan plans)
            (let* ((name (plist-get plan :export))
                   (address (nelisp-eln-limple--entry handle plan link)))
              (when (gethash name entries) (error "ELN LIMPLE: repeated export"))
              (nelisp-eln-limple--initializers unit plan)
              (puthash name (list plan address) entries)))
          (let ((top (gethash "top_level_run" entries))
                (nelisp-eln-limple--loading-unit unit))
            (unless (and top (= (plist-get (car top) :minimum) 1)
                         (= (plist-get (car top) :maximum) 1))
              (error "ELN LIMPLE: invalid top-level arity"))
            (let* ((primitives nelisp-eln-limple-code--guarded-operations)
                   (guards (alloc-bytes (* 16 (length primitives)) 8)))
              (dotimes (word (* 2 (length primitives)))
                (ptr-write-u64 guards (* 8 word) 0))
              (setf (nelisp-eln-limple--unit-guards unit)
                    (nelisp-eln-limple--function-cells primitives guards)
                    (nelisp-eln-limple--unit-imports unit)
                    (nelisp-eln-registration--install-rooted-imports
                     link nelisp-eln-limple-code-imports (list guards))))
            (nelisp-eln-limple--prepare-lambdas unit (car top))
            (let ((function (nelisp-eln-limple--subr
                             unit "top_level_run" 'top-level-run 1 1 '(nil nil nil))))
              ;; A top-level effect may publish a callable before signaling.
              ;; Its descriptor owns the live handle even on that exit.
              (setq entered t)
              (unwind-protect (funcall function unit)
                (setf (nelisp-eln-limple--unit-ephemeral unit) nil)))))
      (unless entered (nelisp-eln-system-loader-close handle)))))

(provide 'nelisp-eln-limple)
