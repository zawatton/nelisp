;;; nelisp-eln-emitter.el --- pinned GNU .eln leaf emitter -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; This emitter targets one explicit GNU Emacs 31.1 x86-64 ABI profile. It
;; lowers an existing NeLisp AOT defun IR node in the supported subset
;; (immediate fixnum return, one-argument identity, or bounded one-argument
;; conditionals over argument/fixnum/nil values) into GNU Lisp_Object ABI
;; code and a real native-comp registration unit. This is not a general
;; compiler or portable ELN ABI.

;;; Code:

;; Owned by emacs-parity-core-vars.el.
(defvar nelisp--eln-abi-target)
;; Owned by emacs-parity-core-vars.el.
(defvar nelisp--eln-abi-hash)
;; Owned by emacs-parity-core-vars.el.
(defvar nelisp--eln-abi-imports)
(declare-function nelisp--initialize-eln-abi "emacs-parity-core-vars" ())

;; `--symbol-name' and `--top-level-code' now live in
;; `nelisp-eln-emitter-templates.el' (pure byte/string construction, no
;; dependency on either require below); required here so this file keeps
;; defining them under their original names for `nelisp-eln-emitter-write-ir'
;; and friends. See that file's commentary for why the split exists: it lets
;; `nelisp-eln-registration.el' authenticate a genuine GNU artifact's c-name
;; mangling and recognize a self-emitted fixture's top_level_run shape
;; without ever loading the two heavy requires immediately below.
(require 'nelisp-eln-emitter-templates)
(require 'nelisp-aot-compiler)
(require 'nelisp-elf-write)

(defconst nelisp-eln-emitter-gnu31-profile
  '(:producer-version "31.1"
    :target "x86_64-linux"
    :abi-hash "ba35c031"
    :register-subr-slot 1030)
  "Pinned profile observed from GNU Emacs 31.1 x86-64 native compilation.
The hash and import slot jointly identify the producer ABI; they are not
inferred from the ELF machine field and do not imply compatibility with
other Emacs builds.")

(defconst nelisp-eln-emitter--data-layout
  '((d_reloc 0 8)
    (d_reloc_eph 8 32)
    (current_thread_reloc 40 8)
    (f_symbols_with_pos_enabled_reloc 48 8)
    (freloc_link_table 56 8)
    (comp_unit 64 8))
  "Disjoint GNU ELF data cells used by this registration unit.")

(defun nelisp-eln-emitter--validate-data-layout (&optional layout)
  "Signal if exported writable data-cell ranges overlap."
  (let ((end 0))
    (dolist (cell (or layout nelisp-eln-emitter--data-layout))
      (let ((start (nth 1 cell)) (size (nth 2 cell)))
        (unless (and (= start end) (> size 0))
          (error "ELN emitter: invalid or overlapping data cell %S" cell))
        (setq end (+ start size))))
    end))

(defun nelisp-eln-emitter--u64 (n)
  "Return N as eight little-endian bytes."
  (unless (and (integerp n) (<= 0 n) (< n 18446744073709551616))
    (error "ELN emitter: out-of-range u64 %S" n))
  (let ((bytes nil) (i 0))
    (while (< i 8)
      (push (logand (ash n (* -8 i)) 255) bytes)
      (setq i (1+ i)))
    (apply #'unibyte-string (nreverse bytes))))

(defun nelisp-eln-emitter--repeat-byte (byte count)
  "Return COUNT copies of raw BYTE."
  (let ((bytes nil))
    (while (> count 0)
      (push byte bytes)
      (setq count (1- count)))
    (apply #'unibyte-string (nreverse bytes))))

(defun nelisp-eln-emitter--static-object (value)
  "Serialize VALUE in GNU comp.c static_obj_t format."
  (let* ((payload (with-no-warnings
                    (string-as-unibyte (prin1-to-string value))))
         (nul-payload (concat payload (unibyte-string 0))))
    (concat (nelisp-eln-emitter--u64 (length nul-payload)) nul-payload)))

(defun nelisp-eln-emitter--bytecode (value)
  "Return x86-64 SysV function bytes returning GNU fixnum VALUE."
  (unless (and (integerp value) (<= 0 value) (<= value #x1fffffff))
    (error "ELN emitter: only nonnegative 29-bit fixnums are supported"))
  (let ((word (logior (ash value 2) 2)))
    (apply #'unibyte-string
           (append '(#xb8)
                   (list (logand word 255)
                         (logand (ash word -8) 255)
                         (logand (ash word -16) 255)
                         (logand (ash word -24) 255))
                   '(#xc3)))))

(defun nelisp-eln-emitter--u64-immediate (value)
  "Return little-endian bytes for the GNU Lisp_Object fixnum VALUE."
  (unless (and (integerp value)
               (<= (- (ash 1 61)) value)
               (< value (ash 1 61)))
    (error "ELN emitter: fixnum outside GNU 64-bit range: %S" value))
  (nelisp-eln-emitter--u64
   (logand (logior (ash value 2) 2) #xffffffffffffffff)))

(defun nelisp-eln-emitter--patch-rel32 (code field target)
  "Patch CODE's signed rel32 at FIELD to point to TARGET."
  (let ((disp (- target (+ field 4))))
    (unless (and (<= (- (ash 1 31)) disp) (< disp (ash 1 31)))
      (error "ELN emitter: conditional branch displacement is out of range"))
    (concat (substring code 0 field)
            (apply #'unibyte-string
                   (mapcar (lambda (shift)
                             (logand (ash disp (- shift)) 255))
                           '(0 8 16 24)))
            (substring code (+ field 4)))))

(defun nelisp-eln-emitter--expression-bytecode (node parameter)
  "Emit bounded GNU Lisp_Object code for NODE and PARAMETER.
Keep the incoming argument in RDI while every expression result uses RAX."
  (unless (and (vectorp node) (> (length node) 0))
    (error "ELN emitter: expected expression IR node"))
  (pcase (nelisp-aot-compiler--ir-kind node)
    ('ref
     (unless (and (eq (nelisp-aot-compiler--ir-get node :var) parameter)
                  (eq (nelisp-aot-compiler--ir-get node :reg) 'rdi)
                  (equal (nelisp-aot-compiler--ir-get node :slot) 0)
                  (eq (nelisp-aot-compiler--ir-get node :class) 'gp))
       (error "ELN emitter: unsupported argument reference IR"))
     (unibyte-string #x48 #x89 #xf8))
    ('imm
     (unless (and (> (length node) 1) (eq (aref node 1) :value))
       (error "ELN emitter: immediate IR has no explicit value"))
     (let ((value (nelisp-aot-compiler--ir-get node :value)))
       (if (null value)
           (unibyte-string #x31 #xc0)
         (concat (unibyte-string #x48 #xb8)
                 (nelisp-eln-emitter--u64-immediate value)))))
    ('if
     (let* ((test (nelisp-eln-emitter--expression-bytecode
                   (nelisp-aot-compiler--ir-get node :test) parameter))
            (then (nelisp-eln-emitter--expression-bytecode
                   (nelisp-aot-compiler--ir-get node :then) parameter))
            (else (nelisp-eln-emitter--expression-bytecode
                   (nelisp-aot-compiler--ir-get node :else) parameter))
            (prefix (concat test (unibyte-string #x48 #x85 #xc0
                                                 #x0f #x84 0 0 0 0)
                             then (unibyte-string #xe9 0 0 0 0)))
            (else-start (length prefix))
            (end (+ else-start (length else)))
            (patched (nelisp-eln-emitter--patch-rel32 prefix
                                                       (+ (length test) 5)
                                                       else-start)))
       (setq patched
             (nelisp-eln-emitter--patch-rel32
              patched (+ (length test) 10 (length then)) end))
       (concat patched else)))
    (_ (error "ELN emitter: unsupported expression IR kind %S"
              (nelisp-aot-compiler--ir-kind node)))))

(defun nelisp-eln-emitter--nelisp-profile ()
  "Return the leaf producer profile for NeLisp's public compiler."
  (require 'emacs-parity-core-vars)
  (nelisp--initialize-eln-abi)
  (list :producer-version emacs-version
        :target nelisp--eln-abi-target
        :abi-hash nelisp--eln-abi-hash
        :register-subr-slot (car (assq 1030 nelisp--eln-abi-imports))))

(defun nelisp-eln-emitter--profile-p (profile)
  "Validate PROFILE against the profiles supported by the leaf emitter."
  (or (equal profile nelisp-eln-emitter-gnu31-profile)
      (equal profile (nelisp-eln-emitter--nelisp-profile))))

(defun nelisp-eln-emitter--validate-ir (ir)
  "Return (NAME ARITY KIND VALUE) for the supported AOT defun leaf IR."
  (unless (and (vectorp ir)
               (eq (nelisp-aot-compiler--ir-kind ir) 'defun)
               (symbolp (nelisp-aot-compiler--ir-get ir :name)))
    (error "ELN emitter: expected an AOT defun IR node"))
  (let* ((name (nelisp-aot-compiler--ir-get ir :name))
         (params (nelisp-aot-compiler--ir-get ir :params))
         (body (nelisp-aot-compiler--ir-get ir :body)))
    (cond
     ((and (null params)
           (not (nelisp-aot-compiler--ir-get ir :rest-p))
           (not (nelisp-aot-compiler--ir-get ir :variadic))
           (vectorp body)
           (eq (nelisp-aot-compiler--ir-kind body) 'imm)
           (integerp (nelisp-aot-compiler--ir-get body :value)))
      (list name 0 'constant (nelisp-aot-compiler--ir-get body :value)))
     ((and (consp params) (null (cdr params)) (symbolp (car params))
           (not (nelisp-aot-compiler--ir-get ir :rest-p))
           (not (nelisp-aot-compiler--ir-get ir :variadic))
           (equal (nelisp-aot-compiler--ir-get ir :param-regs) '(rdi))
           (eq (nelisp-aot-compiler--ir-get ir :param-class) 'gp)
           (equal (nelisp-aot-compiler--ir-get ir :param-classes) '(gp))
           (= (nelisp-aot-compiler--ir-get ir :fixed-param-count) 1)
           (vectorp body)
           (eq (nelisp-aot-compiler--ir-kind body) 'ref)
           (eq (nelisp-aot-compiler--ir-get body :var) (car params))
           (eq (nelisp-aot-compiler--ir-get body :reg) 'rdi)
           (= (nelisp-aot-compiler--ir-get body :slot) 0)
           (eq (nelisp-aot-compiler--ir-get body :class) 'gp))
     (list name 1 'identity nil))
     ((and (consp params) (null (cdr params)) (symbolp (car params))
           (not (nelisp-aot-compiler--ir-get ir :rest-p))
           (not (nelisp-aot-compiler--ir-get ir :variadic))
           (equal (nelisp-aot-compiler--ir-get ir :param-regs) '(rdi))
           (eq (nelisp-aot-compiler--ir-get ir :param-class) 'gp)
           (equal (nelisp-aot-compiler--ir-get ir :param-classes) '(gp))
           (= (nelisp-aot-compiler--ir-get ir :fixed-param-count) 1)
           (memq (nelisp-aot-compiler--ir-kind body) '(if imm ref)))
      ;; Validate by emitting once before the artifact-writing path begins.
      (list name 1 'expression
            (nelisp-eln-emitter--expression-bytecode body (car params))))
     (t
      (error "ELN emitter: unsupported AOT leaf IR shape")))))

(defun nelisp-eln-emitter--link-unit (output text rodata data symbols relocs)
  "Write and link one ELF unit at OUTPUT."
  (let* ((output (expand-file-name output))
         (dir (file-name-directory output))
         (ld (or (if (fboundp 'nelisp-comp--find-linker)
                     (nelisp-comp--find-linker)
                   (executable-find "ld"))
                 (signal 'native-compiler-error '("Cannot find linker program ld"))))
         object linked)
    (when (file-exists-p output)
      (error "ELN emitter: refusing to overwrite %s" output))
    (unless (file-directory-p dir)
      (error "ELN emitter: output directory does not exist: %s" dir))
    (unwind-protect
        (progn
          (setq object (make-temp-file (expand-file-name ".nelisp-eln-unit-" dir))
                linked (make-temp-file (expand-file-name ".nelisp-eln-linked-" dir)))
          (nelisp-elf-write-binary
           object
           (list :e-type 'rel :machine 'x86_64
                 :text text :rodata rodata :data data
                 :symbols symbols :relocs relocs))
          (with-temp-buffer
            (let ((status (condition-case err
                              (call-process ld nil t nil
                                            "-shared" "-Bsymbolic" "-z" "noexecstack"
                                            "--build-id=none"
                                            "-o" linked object)
                            (file-error
                             (signal 'native-compiler-error
                                     (list (format "Cannot run linker %s: %s"
                                                   ld (error-message-string err))))))))
              (unless (eq status 0)
                (signal 'native-compiler-error
                        (list (format "Linker %s failed (%s): %s"
                                      ld status (buffer-string)))))))
          (rename-file linked output nil)
          (setq linked nil)
          output)
      (when object (ignore-errors (delete-file object)))
      (when linked (ignore-errors (delete-file linked))))))

(defun nelisp-eln-emitter--section (entries section alignment type)
  "Lay out entry bytes and their local relocations in SECTION.
Each entry has the form (NAME BYTES RELOCS). Return bytes, symbols and
relocations in section order."
  (let ((offset 0) chunks symbols relocs)
    (dolist (entry entries)
      (let* ((name (nth 0 entry))
             (bytes (nth 1 entry))
             (padding (mod (- offset) alignment)))
        (when (> padding 0)
          (push (nelisp-eln-emitter--repeat-byte
                 (if (eq section 'text) #x90 0) padding)
                chunks)
          (setq offset (+ offset padding)))
        (push (list :name name :value offset :size (length bytes)
                    :section section :bind 'global :type type)
              symbols)
        (dolist (reloc (nth 2 entry))
          (push (plist-put (copy-sequence reloc) :offset
                           (+ offset (plist-get reloc :offset)))
                relocs))
        (push bytes chunks)
        (setq offset (+ offset (length bytes)))))
    (list (apply #'concat (nreverse chunks))
          (nreverse symbols) (nreverse relocs))))

(defun nelisp-eln-emitter--write-unit (output functions blobs data-layout)
  "Emit FUNCTIONS, static-object BLOBS and writable DATA-LAYOUT as an ELN.
FUNCTIONS are (NAME BYTES RELOCS) entries. BLOBS are (NAME VALUE)
entries in GNU static-object format. DATA-LAYOUT gives each exported
writable object's symbol, offset in the data section, and byte size."
  (let* ((text (nelisp-eln-emitter--section functions 'text 16 'func))
         (rodata
          (nelisp-eln-emitter--section
           (mapcar (lambda (blob)
                     (list (car blob)
                           (nelisp-eln-emitter--static-object (cadr blob))))
                   blobs)
           'rodata 8 'object))
         (size (nelisp-eln-emitter--validate-data-layout data-layout))
         data-symbols)
    (dolist (cell data-layout)
      (push (list :name (symbol-name (car cell)) :value (nth 1 cell)
                  :size (nth 2 cell) :section 'data :bind 'global :type 'object)
            data-symbols))
    (nelisp-eln-emitter--link-unit
     output (car text) (car rodata) (make-string size 0)
     (append (nth 1 text) (nreverse data-symbols) (nth 1 rodata))
     (nth 2 text))))

(defun nelisp-eln-emitter-write-ir (ir output &optional profile docs)
  "Emit supported AOT defun IR as a real .eln at OUTPUT.
PROFILE selects an x86-64 leaf ABI. DOCS is the optional one-entry vector
of native function documentation."
  (let* ((abi (or profile nelisp-eln-emitter-gnu31-profile))
         (entry (nelisp-eln-emitter--validate-ir ir))
         (name (nth 0 entry))
         (arity (nth 1 entry))
         (kind (nth 2 entry))
         (value (nth 3 entry))
         (c-name (nelisp-eln-emitter--symbol-name name))
         (top (nelisp-eln-emitter--top-level-code arity))
         (function-bytes
          (pcase kind
            ('identity (unibyte-string #x48 #x89 #xf8 #xc3))
            ('expression (concat value (unibyte-string #xc3)))
            (_ (nelisp-eln-emitter--bytecode value)))))
    (unless (nelisp-eln-emitter--profile-p abi)
      (error "ELN emitter: unsupported GNU ABI profile %S" abi))
    ;; The top-level template carries the displacement of the pinned slot.
    (unless (= (plist-get abi :register-subr-slot) 1030)
      (error "ELN emitter: unsupported registration slot %S"
             (plist-get abi :register-subr-slot)))
    (nelisp-eln-emitter--write-unit
     output
     (list (list c-name function-bytes)
           (list "top_level_run" (car top) (cadr top)))
     (list (list "freloc_hash_blob" (plist-get abi :abi-hash))
           (list "text_data_reloc_blob" [nil])
           (list "text_data_reloc_eph_blob" (vector 0 name c-name '(0 nil nil)))
           (list "text_optim_qly_blob" '((native-comp-speed . 2)
                                         (native-comp-debug . 0)))
           (list "text_data_fdoc_blob" (or docs [nil])))
     nelisp-eln-emitter--data-layout)))

(provide 'nelisp-eln-emitter)

;;; nelisp-eln-emitter.el ends here
