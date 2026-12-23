;;; nelisp-fxir-native-install.el --- native prelude closures (nativecomp N1)  -*- lexical-binding: t -*-

;; Spliced into the boot source after the prelude, with `nelisp-nc--table'
;; defined just before it (generated from lisp/nelisp-fxir-native-data.el).
;; A table row is (NAME ID TEXT [:mutant]), TEXT the printed (CALLEES IR
;; ARITY): the fxir native function nc_ID was lowered from, the names its
;; call nodes call and the record's (MIN MAX REST-INDEX); `nelisp-nc--row'
;; reads it for the comparison (compall2: kept as text so the table costs
;; the collector one string per row).  A live fx record
;; whose code compiles again to the same fxir with the same callees gets its
;; NLOCALS slot replaced by -(16+ID); the word VM then runs nc_ID.  The code
;; vector, its constants and call-site caches stay the live ones (read by the
;; native code where the VM reads them), so redefinition (a new closure body
;; has no record), advice and fset (calls go through the function cell) behave
;; as on the VM; only GNU's opcode primitives (car, eq, aref, ...) are inlined,
;; as the byte compiler does.  A mismatch leaves the record on the VM.  A
;; :mutant row (the negative control: a deliberately wrong `<') is never
;; installed here; `nelisp-nc-select' switches a record to it on request.

;; The standalone runtime wraps a closure's (closure ENV ARGS . BODY) list
;; in a heap-kind-23 object; the code below reads the list.
(defun nelisp-nc--closure-list (fn)
  "FN's (closure ENV ARGS . BODY) list, or FN itself."
  (or (and (fboundp 'nelisp--closure-cons) (nelisp--closure-cons fn)) fn))

(defun nelisp-nc--recompile (fn)
  "(CODE NLOCALS IR) of closure FN compiled as `nelisp--fx-register-fn' does."
  (setq fn (nelisp-nc--closure-list fn))
  (when (and (eq (car-safe fn) 'closure) (nelisp--fx-env-ok-p (nth 1 fn)))
    (let* ((nelisp--fx-dynamic (null (nth 1 fn)))
           (args (nth 2 fn)) (body (nthcdr 3 fn))
           (nelisp--fx-declared (remq t (nth 1 fn)))
           (shape (nelisp--fx-arglist-shape args)))
      (when (and shape (or nelisp--fx-dynamic (not (cl-some #'nelisp--fx-special-p (car shape))))
                 (not (nelisp--fx-hopeless-p body)))
        (let* ((nelisp--fx-missing nil) (nelisp--fx-called nil) (inhibit-message t)
               (macros (nelisp--fx-macros-used body))
               (nelisp--fx-expand (and macros t))
               (nelisp--fx-outer-env (nth 1 fn))
               (nelisp--fx-want-ir t)
               (c (condition-case nil (nelisp--fx-compile (cons 'progn (if (and (stringp (car body)) (cdr body)) (cdr body) body)) (car shape))
                    (error nil))))
          (when c (list (car c) (cdr c) (gethash (car c) nelisp--fx-ir-table))))))))

(defun nelisp-nc--code-same-p (a b)
  "Non-nil when A and B have the same code and call-site names.
Fresh symbols of the same name must correspond one-to-one. In particular,
late let instructions embed the names of macro-generated locals. Native
code reads the live symbol operands from its record at execution time."
  (and (= (length a) (length b))
       (let ((i 0) (ok t) (fresh nil))
         (while (and ok (< i (length a)))
           (let ((x (aref a i)) (y (aref b i)))
             (when (and (vectorp y) (= (length y) 5)
                        (eq (aref y 0) 'nelisp--fx-closure-template))
               (setq y (aref y 1)))
             (setq ok
                   (cond
                    ((and (vectorp x) (vectorp y) (> (length x) 0) (> (length y) 0))
                     (equal (aref x 0) (aref y 0)))
                    ((and (symbolp x) (symbolp y)
                          (string= (symbol-name x) (symbol-name y))
                          (not (memq (intern-soft (symbol-name x)) (list x y))))
                     (let ((known (assq x fresh)))
                       (if (or known (rassq y fresh))
                           (and known (eq (cdr known) y))
                         (push (cons x y) fresh))))
                    (t (equal x y)))))
           (setq i (1+ i)))
         ok)))

;; The descriptor holds the source form (for late special bindings), the
;; reversed capture layout, and the shared (ARGS . BODY) tail. The tail keeps
;; the weak FX-table key alive across dump and reload. Runtime capture entries
;; are either argument indices or bare declaration symbols.
(defun nelisp--fx-marker-lambda (tail env)
  "Instantiate a prepared closure with TAIL and declaration-only ENV."
  (nelisp--closure-make (cons 'closure (cons (copy-sequence env) tail))))

(defun nelisp-nc--prepare-lambda (node code bindings marker-only)
  "Prepare NODE's lambda form with BINDINGS from its live CODE vector.
With MARKER-ONLY, the call site has no binding cells and can copy its
prepared declaration environment directly."
  (let* ((site (cadr node))
         (operand (cadr (nth 3 node)))
         (environment (cadr (nth 4 node)))
         (form (aref code operand))
         (env (aref code environment)))
    (unless (vectorp form)
      (let* ((cells (mapcar (lambda (name) (cons name nil)) bindings))
             (lambda-form (cadr form))
             ;; Give the template a private body key for its FX record.
             (proto (list 'function
                          (cons 'lambda (cons (cadr lambda-form)
                                              (copy-sequence (cddr lambda-form))))))
             (closure (nelisp--closure-cons (eval proto (append cells env))))
             (body (nthcdr 3 closure))
             (layout nil))
        ;; The captured-argument VM expects lexical cells in the legacy
        ;; order. Keep ordered declaration-only contexts for marker templates.
        (when (eq (car-safe (nth 1 closure)) -1)
          (let ((entries (cdr (nth 1 closure))))
            (when (or (equal entries '(t)) (cl-every #'consp entries))
              (setcar (cdr closure) (reverse entries)))))
        (dolist (entry (nth 1 closure))
          (push (if (consp entry) (cl-position (car entry) bindings) entry) layout))
        (when (and body (not (memq nil layout)))
          (let ((nelisp--fx-template-body body))
            (nelisp--fx-register-fn nil closure))
          (let ((record (gethash body nelisp--fx-table)))
            (when (vectorp record)
              (let ((body-code (aref record 0)))
                (nelisp-nc--prepare-closures (gethash body-code nelisp--fx-ir-table)
                                            body-code marker-only))
              (if marker-only
                  (progn
                    ;; Materialize the constructor now so the restored image
                    ;; doesn't compile it on the first call.
                    (nelisp--fx-register 'nelisp--fx-marker-lambda)
                    (aset code operand (cddr closure))
                    (aset code environment (nth 1 closure))
                    (aset code site (vector 'nelisp--fx-marker-lambda nil nil nil nil nil)))
                (aset code operand
                      (vector 'nelisp--fx-closure-template form layout (cddr closure) 'closure))))))))))

(defun nelisp-nc--prepare-closures (ir code &optional marker-only)
  "Prepare lambda templates at the closure construction sites in IR.
With MARKER-ONLY, prepare only closures without captured bindings."
  (when (consp ir)
    (when (eq (car ir) :call)
      (let ((site (aref code (cadr ir))))
        (when (and (vectorp site) (= (length site) 6)
                   (eq (aref site 0) 'nelisp--fx-lambda)
                   (eq (car-safe (nth 3 ir)) :const)
                   (eq (car-safe (nth 4 ir)) :const)
                   (or (not marker-only) (null (aref site 5))))
          (condition-case nil
              (nelisp-nc--prepare-lambda ir code (aref site 5) marker-only)
            (error nil)))))
    (dolist (child ir)
      (nelisp-nc--prepare-closures child code marker-only))))

(defun nelisp-nc--prepare-warm-closures (fn record)
  "Prepare declaration-only closures in FN's dump-resident VM RECORD."
  (let ((code (aref record 0)))
    (when (and (>= (aref record 1) 0)
               (seq-some (lambda (op)
                           (and (vectorp op) (= (length op) 6)
                                (eq (aref op 0) 'nelisp--fx-lambda)
                                (null (aref op 5))))
                         code))
      (let ((compiled (nelisp-nc--recompile fn)))
        (when (and (nth 2 compiled)
                   (= (aref record 1) (cadr compiled))
                   (nelisp-nc--code-same-p (car compiled) code))
          (nelisp-nc--prepare-closures (nth 2 compiled) code t))))))

(defun nelisp-nc--callees (ir code)
  "Callee names of IR's call nodes in walk order, read from CODE."
  (let ((out nil))
    (cl-labels ((walk (n)
                  (when (consp n)
                    (cond ((eq (car n) :call)
                           (let ((c (aref code (nth 1 n))))
                             (push (if (vectorp c) (aref c 0) c) out))
                           (mapc #'walk (nthcdr 3 n)))
                          ((eq (car n) :inline) (mapc #'walk (nthcdr 3 n)))
                          ((eq (car n) :let)
                           (dolist (it (nth 1 n)) (walk (nth 2 it)))
                           (walk (nth 2 n)))
                          ((memq (car n) '(:const :slot :varref :alias :late-ref :late-special-p)) nil)
                          ((memq (car n) '(:setslot :late-set)) (walk (nth 2 n)))
                          (t (mapc #'walk (cdr n)))))))
      (walk (nth 1 ir)))
    (nreverse out)))

(defvar nelisp-nc--converted nil "Names whose fx record runs native code.")
(defvar nelisp-nc--last-row nil "The row `nelisp-nc--convert' last converted.")

(defvar nelisp-nc--install-tokens)

(defun nelisp-nc--unpack-row-text (text)
  "Expand the token abbreviations in packed installation record TEXT."
  ;; The packer only abbreviates records with no existing tildes.
  ;; Avoid seeding the runtime dump's regexp state as a side effect.
  (let ((start 1) pieces next)
    (while (setq next (string-search "~" text start))
      (push (substring text start next) pieces)
      (push (aref nelisp-nc--install-tokens (- (aref text (1+ next)) ?a)) pieces)
      (setq start (+ next 2)))
    (push (substring text start) pieces)
    (apply #'concat (nreverse pieces))))

(defun nelisp-nc--read-row-text (text)
  "Read a generated installation record from TEXT."
  (when (= (aref text 0) ?~)
    (setq text (nelisp-nc--unpack-row-text text)))
  (car (read-from-string text)))

(defun nelisp-nc--unpack-table ()
  "Expand packed row text once before saving a runtime dump."
  (setq nelisp-nc--table
        (mapcar
         (lambda (row)
           (let ((text (nth 2 row)))
             (if (= (aref text 0) ?~)
                 (append (list (car row) (nth 1 row) (nelisp-nc--unpack-row-text text))
                         (nthcdr 3 row))
               row)))
         nelisp-nc--table)))

(defun nelisp-nc--row (name &optional mutant)
  "NAME's row as (NAME ID CALLEES IR ARITY [:mutant]), its TEXT read, or nil."
  (let ((rows nelisp-nc--table) (found nil))
    (while (and rows (not found))
      (when (and (eq (car (car rows)) name)
                 (eq (and (memq :mutant (car rows)) t) (and mutant t)))
        (setq found (car rows)))
      (setq rows (cdr rows)))
    (when found
      (append (list (car found) (nth 1 found))
              (nelisp-nc--read-row-text (nth 2 found))
              (nthcdr 3 found)))))

(defun nelisp-nc--convert (name fn &optional mutant)
  "Switch NAME's fx record (closure FN) to its native function when the fxir matches."
  (let* ((fn (nelisp-nc--closure-list fn))
         (rec (and (eq (car-safe fn) 'closure) (gethash (nthcdr 3 fn) nelisp--fx-table)))
         ;; The row text is parsed only for a function that has a record.
         (row (and (vectorp rec) (nelisp-nc--row name mutant))))
    (when row
      (progn
        (when (and (vectorp rec) (> (length rec) 7) (integerp (aref rec 1))
                   (not (= (aref rec 1) -1)))
          (let ((c (nelisp-nc--recompile fn)))
            (when (and c (nth 2 c)
                       (equal (list (aref rec 2) (aref rec 5) (aref rec 6)) (nth 4 row))
                       (nelisp-nc--code-same-p (car c) (aref rec 0))
                       (equal (nth 2 c) (nth 3 row))
                       (equal (nelisp-nc--callees (nth 2 c) (car c)) (nth 2 row)))
              (unless mutant (nelisp-nc--prepare-closures (nth 2 c) (aref rec 0)))
              (aset rec 1 (- -16 (nth 1 row)))
              (unless mutant (push name nelisp-nc--converted))
              (setq nelisp-nc--last-row row)
              t)))))))

(defun nelisp-fxir-native-function-p (function)
  "Non-nil when FUNCTION has a native FXIR row for its source closure shape.
This backend retains source closure objects, unlike GNU ELN subrs."
  (let* ((closure (nelisp-nc--closure-list function))
         (head (and (eq (car-safe closure) 'closure)
                    (gethash (nthcdr 3 closure) nelisp--fx-table)))
         (records (and (vectorp head)
                       (cons head (and (> (length head) 10) (aref head 10)))))
         found)
    (while (and records (not found))
      (let ((record (car records)))
        (setq found (and (> (length record) 9) (<= (aref record 1) -16)
                         (nelisp--fx-same-list-p (nth 1 closure) (aref record 8))
                         (nelisp--fx-same-list-p (nth 2 closure) (aref record 9)))))
      (setq records (cdr records)))
    found))

(defun nelisp-nc-select (name mode)
  "Run NAME's record on MODE: `native', `vm' or `mutant'.  Answers non-nil on success.
For transcripts (tools/ai/nc1-native-check.sh): `vm' gives the record back
its compiled NLOCALS."
  (let* ((fn (nelisp-nc--closure-list (symbol-function name)))
         (rec (and (eq (car-safe fn) 'closure) (gethash (nthcdr 3 fn) nelisp--fx-table))))
    (when (vectorp rec)
      (if (eq mode 'vm)
          (let ((c (nelisp-nc--recompile fn)))
            (when c (aset rec 1 (cadr c)) t))
        (progn
          ;; Back to the VM first, so the comparison sees compiled NLOCALS.
          (let ((c (nelisp-nc--recompile fn))) (when c (aset rec 1 (cadr c))))
          (nelisp-nc--convert name fn (eq mode 'mutant)))))))
