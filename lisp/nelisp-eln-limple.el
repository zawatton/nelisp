;;; nelisp-eln-limple.el --- Load NeLisp's rooted ELN units -*- lexical-binding: t; -*-

(require 'nelisp-eln-registration)
(require 'nelisp-eln-limple-code)
(require 'nelisp-eln-limple-handlers)
(require 'nelisp-native-load)
(require 'nelisp-native-poll)

(defvar nelisp-eln-limple--loading-unit nil)
(defvar nelisp-eln-limple--last-registered nil)
(defvar nelisp-eln-limple--documentation (make-hash-table :test 'eq :weakness 'key))
(defvar nelisp--command-implementation-specs)

(defun nelisp-eln-limple--top-export-p (name)
  (and (stringp name)
       (or (member name '("top_level_run" "late_top_level_run"))
           (string-match-p "\\`top_level_run_chunk_[1-9][0-9]*\\'" name))))

(defun nelisp-eln-limple--set-internal (symbol value)
  (require 'nelisp-eln-runtime-services)
  (nelisp-eln-runtime-services-set-internal symbol value nil 0))

;; Replace NeLisp's autoloads while preserving genuine GNU primitives.
(when (or (not (fboundp 'comp--register-lambda))
          (autoloadp (symbol-function 'comp--register-lambda)))
  (defun comp--register-lambda (&rest args)
    "Register anonymous lambda during the load phase."
    (if (and (= (length args) 7) nelisp-eln-limple--loading-unit)
        (apply #'nelisp-eln-limple-register-lambda args)
      (signal 'wrong-number-of-arguments (list 'comp--register-lambda (length args))))))

(when (or (not (fboundp 'comp--register-subr))
          (autoloadp (symbol-function 'comp--register-subr)))
  (defun comp--register-subr (&rest args)
    "Register exported subr during the load phase."
    (if (and (= (length args) 7) nelisp-eln-limple--loading-unit)
        (apply #'nelisp-eln-limple-register-subr args)
      (signal 'wrong-number-of-arguments (list 'comp--register-subr (length args))))))

(defun nelisp-eln-limple--subr-documentation (original function)
  (let ((doc (gethash function nelisp-eln-limple--documentation t)))
    (if (eq doc t) (funcall original function) doc)))

(advice-add 'internal-subr-documentation :around
            #'nelisp-eln-limple--subr-documentation)

(cl-defstruct (nelisp-eln-limple--unit (:constructor nelisp-eln-limple--make-unit))
  handle persistent ephemeral docs plans lambdas prototypes imports guards targets target-roots)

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
    ('(handler-match) (symbol-function 'nelisp-eln-limple-handlers-match))
    ('(handler-cleanup) (symbol-function 'nelisp-eln-limple-handlers-cleanup))
    ('(set-internal) (symbol-function 'nelisp-eln-limple--set-internal))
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
    (`(closure-prototype . ,index)
     (let ((object (or (gethash index (nelisp-eln-limple--unit-prototypes unit))
                       (aref (nelisp-eln-limple--unit-persistent unit) index))))
       (unless (byte-code-function-p object)
         (error "ELN LIMPLE: invalid bytecode closure prototype"))
       object))
    (`(ephemeral . ,index) (aref (nelisp-eln-limple--unit-ephemeral unit) index))
    (_ (error "ELN LIMPLE: invalid constant relocation"))))

(defun nelisp-eln-limple--primitive-definition-p (name definition)
  (or (and (subr-primitive-p definition)
           (equal (symbol-name name) (subr-name definition)))
      (and (memq name '(car-safe cdr-safe))
           (byte-code-function-p definition)
           ;; GNU 31.1's bytecode for the shipped one-argument definitions:
           ;; dup, consp, goto-if-nil-else-pop 7, dup, car/cdr, return.
           ;; Match the executable slots without snapshotting the function
           ;; cells at startup or trusting a definition installed before load.
           (eq (aref definition 0) 257)
           (equal (aref definition 1)
                  (unibyte-string 137 58 133 7 0 137
                                  (if (eq name 'car-safe) 64 65) 135))
           (equal (aref definition 2) [])
           (eq (aref definition 3) 2))))

(defun nelisp-eln-limple--publish-target (unit export name function)
  (let ((target (gethash export (nelisp-eln-limple--unit-targets unit))))
    (when (and target (eq name (car target)) (eq function (symbol-function name)))
      (let* ((entry (gethash export (nelisp-eln-limple--unit-plans unit)))
             (plan (car entry))
             (relocs (plist-get plan :relocations))
             (copy (nth 2 target))
             ;; Poll states take the full activation path. All other init
             ;; values remain rooted by UNIT, including the prepared lambdas.
             (inits
              (when (and copy (not (plist-get plan :rest))
                         (not (cl-find 'poll relocs :key #'cadr)))
                (vconcat (mapcar (lambda (reloc)
                                   (cons (car reloc)
                                         (nelisp-eln-limple--constant unit (cdr reloc))))
                                 relocs))))
             (roots (nelisp-eln-registration--limple-publish-target
                     (nth 1 target) name function (cadr entry) (plist-get plan :arity)
                     (plist-get plan :count) (1+ (plist-get plan :result)) inits copy)))
        (when roots
          (push roots (nelisp-eln-limple--unit-target-roots unit)))))))

(defun nelisp-eln-limple--prepare-targets (unit top address)
  (let* ((targets (plist-get top :unit-targets))
         (entries (nelisp-eln-limple--unit-plans unit))
         (names (make-hash-table :test 'eq))
         (exports (make-hash-table :test 'equal))
         (used (nelisp-eln-limple--unit-targets unit)))
    (unless (and (proper-list-p targets) (<= (length targets) 4096))
      (error "ELN LIMPLE: invalid direct target table"))
    (dolist (target targets)
      (unless (and (consp target) (car target) (symbolp (car target))
                   (stringp (cdr target)) (gethash (cdr target) entries)
                   (plist-get (car (gethash (cdr target) entries)) :direct-entry)
                   (not (gethash (car target) names))
                   (not (gethash (cdr target) exports))
                   (not (nelisp-eln-limple--top-export-p (cdr target))))
        (error "ELN LIMPLE: invalid direct target"))
      (puthash (car target) t names)
      (puthash (cdr target) t exports))
    (let* ((row-size nelisp-eln-limple-code-unit-target-size)
           (table (nelisp-eln-registration--limple-zero-table (* row-size (max 1 (length targets)))))
           (index (vconcat targets))
           (copy (and address (ignore-errors
                                (nelisp-eln-system-loader-libc-symbol "memcpy")))))
      (maphash
       (lambda (_ entry)
         (let* ((plan (car entry))
                (relocs (plist-get plan :relocations)))
           (dolist (block (plist-get plan :blocks))
             (dolist (insn (cdr block))
               (when (eq (car insn) 'invoke-unit)
                 (let* ((id (nth 4 insn))
                        (target (and (< id (length index)) (aref index id))))
                   (unless (and target
                                (equal (cdr (assq (nth 2 insn) relocs))
                                       (cons 'literal (car target))))
                     (error "ELN LIMPLE: direct call disagrees with the target table"))
                   (when address
                     (puthash (cdr target)
                              (list (car target) (+ table (* id row-size))
                                    (and (integerp copy) (> copy 0) copy))
                              used))))))))
       entries)
      table)))

(defun nelisp-eln-limple--subr-targets (unit top)
  (let ((names (or (plist-get top :subr-targets) [])))
    (unless (and (vectorp names) (<= (length names) 4096)
                 (cl-every (lambda (name) (and name (symbolp name))) names))
      (error "ELN LIMPLE: invalid Subr target table"))
    (maphash
     (lambda (_ entry)
       (dolist (block (plist-get (car entry) :blocks))
         (dolist (insn (cdr block))
           (when (eq (car insn) 'invoke-subr)
             (let ((id (nth 4 insn))
                   (binding (assq (nth 2 insn) (plist-get (car entry) :relocations))))
               (unless (and (< id (length names))
                            (if (eq (nth 5 insn) 'set-internal)
                                (and (eq (aref names id) 'set)
                                     (equal (cdr binding) '(set-internal)))
                              (equal (cdr binding) (cons 'literal (aref names id)))))
                 (error "ELN LIMPLE: cached call disagrees with the Subr table")))))))
     (nelisp-eln-limple--unit-plans unit))
    (append names nil)))

(defun nelisp-eln-limple--initializers (unit plan)
  (let ((seen (make-hash-table :test 'eql))
        initializers)
    (unless (proper-list-p (plist-get plan :relocations))
      (error "ELN LIMPLE: invalid relocation list"))
    (dolist (reloc (plist-get plan :relocations))
      (let ((slot (car reloc))
            (binding (cdr reloc)))
        (unless (and (fixnump slot)
                     (< (plist-get plan :arity) slot
                        (or (plist-get plan :handler-start) (plist-get plan :call)))
                     (not (gethash slot seen))
                     (or (not (eq (car binding) 'ephemeral))
                         (nelisp-eln-limple--top-export-p (plist-get plan :export))))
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
               (not (nelisp-eln-limple--top-export-p export)))
    (error "ELN LIMPLE: invalid registration owner"))
  (let ((function (nelisp-eln-limple--subr unit export name min max rest)))
    (defalias name function)
    (nelisp-eln-limple--publish-target unit export name function)
    (put name 'interactive-form (nth 1 rest))
    (put name 'command-modes (nth 2 rest))
    (setq nelisp-eln-limple--last-registered function)))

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
                 (rest (nth 5 args)))
            (unless (and (= (length args) 6) (natnump index) (< index (length data))
                         (not (gethash index lambdas)) (stringp export)
                         (not (nelisp-eln-limple--top-export-p export)))
              (error "ELN LIMPLE: invalid lambda relocation"))
            (let ((function (nelisp-eln-limple--subr
                             unit export 'nelisp-eln-limple--anonymous
                             (nth 2 args) (nth 3 args) rest)))
              ;; GNU's make-closure still expects its original bytecode
              ;; template. Direct calls use the native substitution.
              (when (byte-code-function-p (aref data index))
                (puthash index (aref data index) (nelisp-eln-limple--unit-prototypes unit)))
              (aset data index function)
              (puthash index (cons export function) lambdas))))))))

(defun nelisp-eln-limple--top-plans (entries top)
  (let ((chunks (plist-get top :top-chunks))
        (index 1)
        (ordered (list top)))
    (unless (and (proper-list-p chunks) (< (length chunks) 4096))
      (error "ELN LIMPLE: invalid top-level chunk table"))
    (dolist (name chunks)
      (let ((plan (car (gethash name entries))))
        (unless (and (equal name (format "top_level_run_chunk_%d" index)) plan
                     (eql (plist-get plan :minimum) 1) (eql (plist-get plan :maximum) 1))
          (error "ELN LIMPLE: invalid top-level chunk %S" name))
        (push plan ordered))
      (setq index (1+ index)))
    (nreverse ordered)))

(defun nelisp-eln-limple-load (path)
  "Validate and execute PATH's NeLisp LIMPLE unit."
  (let ((handle (nelisp-eln-system-loader-open path))
        (nelisp-eln-registration--load-tables nil)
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
                      :lambdas (make-hash-table :test 'eql)
                      :prototypes (make-hash-table :test 'eql)
                      :targets (make-hash-table :test 'equal)))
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
                (nelisp-eln-limple--loading-unit unit)
                (nelisp-eln-limple--last-registered nil))
            (unless (and top (= (plist-get (car top) :minimum) 1)
                         (= (plist-get (car top) :maximum) 1))
              (error "ELN LIMPLE: invalid top-level arity"))
            (let* ((primitives nelisp-eln-limple-code--guarded-operations)
                   (guards (nelisp-eln-registration--limple-zero-table (* 16 (length primitives))))
                   (direct (ignore-errors
                             (nelisp-native-load--symbol-addr "nl_native_unit_call_v2")))
                   (poll (ignore-errors
                           (nelisp-native-load--symbol-addr "nl_native_limple_poll_due_v2")))
                   (subr (ignore-errors
                           (nelisp-native-load--symbol-addr "nl_native_limple_subr_v2")))
                   (argv (and subr (ignore-errors
                                     (nelisp-native-load--symbol-addr "nl_subr_argv_call"))))
                   (targets (nelisp-eln-limple--prepare-targets unit (car top) direct))
                   (subrs (nelisp-eln-limple--subr-targets unit (car top)))
                   (subr-table (nelisp-eln-registration--limple-zero-table
                                (* (max 1 (length subrs))
                                   nelisp-eln-limple-code-subr-target-size))))
              (setf (nelisp-eln-limple--unit-guards unit)
                    (list (nelisp-eln-registration--limple-function-cells
                           primitives guards 16 #'nelisp-eln-limple--primitive-definition-p)
                          (and argv subrs
                               (nelisp-eln-registration--limple-function-cells
                                subrs subr-table nelisp-eln-limple-code-subr-target-size
                                #'nelisp-eln-limple--primitive-definition-p argv)))
                    (nelisp-eln-limple--unit-imports unit)
                    (nelisp-eln-registration--install-rooted-imports
                     link nelisp-eln-limple-code-imports
                     (append (list guards targets (or direct 0) (or poll 0)
                                   (or subr 0) subr-table)
                             (if (cl-some #'nelisp-eln-limple-handlers-catcher-p plans)
                                 (mapcar #'nelisp-native-load--symbol-addr
                                         '("nl_ct_active_push" "nl_ct_active_pop" "bf_eq2"))
                               '(0 0 0))
                             (when (cl-some (lambda (plan) (plist-get plan :handler-start)) plans)
                               (let ((binding
                                      (nelisp-eln-registration--limple-probe -2)))
                                 (list (if (and binding (> binding 4096)) binding 0))))))))
            (let ((top-plans (nelisp-eln-limple--top-plans entries (car top))))
              (dolist (plan top-plans)
                (nelisp-eln-limple--prepare-lambdas unit plan))
              ;; A top-level effect may publish a callable before signaling.
              ;; Its descriptor owns the live handle even on that exit.
              (setq entered t)
              (unwind-protect
                  (if (null (cdr top-plans))
                      (funcall (nelisp-eln-limple--subr
                                unit "top_level_run" 'top-level-run 1 1 '(nil nil nil)) unit)
                    (dolist (plan top-plans)
                      (funcall (nelisp-eln-limple--subr
                                unit (plist-get plan :export) 'top-level-run 1 1 '(nil nil nil))
                               unit))
                    nelisp-eln-limple--last-registered)
                (setf (nelisp-eln-limple--unit-ephemeral unit) nil)))))
      (unless entered
        (nelisp-eln-registration--release-load-tables
         nelisp-eln-registration--load-tables)
        (nelisp-eln-system-loader-close handle)))))

(provide 'nelisp-eln-limple)
