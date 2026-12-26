;;; nelisp-wasm-lisp-gc.el --- Collector for the wasm Lisp subset  -*- lexical-binding: t; -*-

;;; Commentary:

;; A mark-sweep collector that never moves an object, and the pass that
;; gives it its roots.
;;
;; Why mark-sweep, and why non-moving: wasm locals and the operand stack
;; cannot be scanned, so the compiled code keeps every value that lives
;; across an allocation in a shadow stack in linear memory
;; (`nelisp-wasm-lisp-gc-root').  Those slots hold tagged words and raw
;; integers alike, so the roots are conservative, and a conservative root
;; cannot be rewritten: the object must stay where it is.  `eq' hash
;; tables, which hash an address, stay valid for the same reason.  Marking
;; inside the heap is precise, by each object's type.
;;
;; The heap is chunks taken from the module's bump allocator.  A chunk is
;; [next][bytes][first block][end][start bitmap][block...], a block is
;; [size | free 2 | mark 1][object], and the bitmap has a bit for each
;; 8 bytes of the chunk, set where a live object starts.

;;; Code:

(require 'cl-lib)

(defvar nelisp-wasm-lisp-gc-threshold (* 8 1024 1024)
  "Bytes allocated before the first collection, and at least between two.")

(defvar nelisp-wasm-lisp-gc-chunk (* 4 1024 1024)
  "Bytes in a heap chunk.")

(defconst nelisp-wasm-lisp-gc-stack-bytes (* 4 1024 1024)
  "Bytes of the shadow stack.")

(defconst nelisp-wasm-lisp-gc-mark-bytes (* 64 1024)
  "Bytes of the mark stack; when it overflows, marking rescans the heap.")

(defconst nelisp-wasm-lisp-gc-cells 48
  "Words of static data the collector keeps its state in.")

;; Offsets of the state cells.
(defconst nelisp-wasm-lisp-gc--sp 0)
(defconst nelisp-wasm-lisp-gc--base 8)
(defconst nelisp-wasm-lisp-gc--limit 16)
(defconst nelisp-wasm-lisp-gc--inflight 24)
(defconst nelisp-wasm-lisp-gc--static-end 32)
(defconst nelisp-wasm-lisp-gc--chunks 40)
(defconst nelisp-wasm-lisp-gc--since 48)
(defconst nelisp-wasm-lisp-gc--live 56)
(defconst nelisp-wasm-lisp-gc--mstack 64)
(defconst nelisp-wasm-lisp-gc--msp 72)
(defconst nelisp-wasm-lisp-gc--overflow 80)
(defconst nelisp-wasm-lisp-gc--count 88)
(defconst nelisp-wasm-lisp-gc--bins 128
  "32 free lists: bin N holds blocks of 8N bytes, bin 31 the larger ones.")

(defun nelisp-wasm-lisp-gc-runtime (cells overflow)
  "The allocator and collector, keeping their state at the address CELLS.
OVERFLOW is the form run when the shadow stack is full."
  (cl-labels ((cell (offset) (+ cells offset))
              (get (offset) `(ptr-read-u64 ,(cell offset) 0))
              (put (offset value) `(ptr-write-u64 ,(cell offset) 0 ,value)))
    `((defun nlw-gc-reset ()
        (seq
         (if (= ,(get nelisp-wasm-lisp-gc--base) 0)
             (let ((stack (alloc-bytes ,nelisp-wasm-lisp-gc-stack-bytes 8)))
               (seq
                ,(put nelisp-wasm-lisp-gc--base 'stack)
                ,(put nelisp-wasm-lisp-gc--limit
                      `(+ stack ,(- nelisp-wasm-lisp-gc-stack-bytes 4096)))
                ,(put nelisp-wasm-lisp-gc--mstack
                      `(alloc-bytes ,nelisp-wasm-lisp-gc-mark-bytes 8))))
           0)
         ,(put nelisp-wasm-lisp-gc--sp (get nelisp-wasm-lisp-gc--base))
         ,(put nelisp-wasm-lisp-gc--inflight 0)))
      (defun nlw-gc-overflow () ,overflow)

      ;; Free lists.
      (defun nlw-gc-bin (p-size)
        (+ ,(cell nelisp-wasm-lisp-gc--bins)
           (if (< p-size 248) p-size 248)))
      (defun nlw-gc-release (p-block p-size)
        (let ((bin (nlw-gc-bin p-size)))
          (seq (ptr-write-u64 p-block 0 (logior p-size 2))
               (ptr-write-u64 p-block 8 (ptr-read-u64 bin 0))
               (ptr-write-u64 bin 0 p-block))))
      ;; Cut P-BLOCK, just unlinked, down to P-SIZE bytes.
      (defun nlw-gc-split (p-block p-size)
        (let ((have (logand (ptr-read-u64 p-block 0) -8)))
          (seq (if (>= (- have p-size) 16)
                   (seq (nlw-gc-release (+ p-block p-size) (- have p-size))
                        (ptr-write-u64 p-block 0 p-size))
                 (ptr-write-u64 p-block 0 have))
               p-block)))
      (defun nlw-gc-pop (p-bin)
        (let ((block (ptr-read-u64 p-bin 0)))
          (seq (if (= block 0) 0 (ptr-write-u64 p-bin 0 (ptr-read-u64 block 8)))
               block)))
      ;; A block of at least P-SIZE bytes, or 0.
      (defun nlw-gc-take (p-size)
        (let ((block 0) (size p-size))
          (seq
           (if (< p-size 248)
               (seq
                (setq block (nlw-gc-pop (nlw-gc-bin p-size)))
                (if (= block 0)
                    (seq (setq size (+ p-size 16))
                         (while (if (= block 0) (< size 248) 0)
                           (seq (setq block (nlw-gc-pop (nlw-gc-bin size)))
                                (setq size (+ size 8))))
                         (if (= block 0) 0 (setq block (nlw-gc-split block p-size))))
                  ;; Drop the free flag.
                  (ptr-write-u64 block 0 p-size)))
             0)
           (if (= block 0)
               ;; First fit among the large blocks.
               (let ((link ,(cell (+ nelisp-wasm-lisp-gc--bins 248))) (at 0))
                 (seq
                  (setq at (ptr-read-u64 link 0))
                  (while (if (= at 0) 0 (< (logand (ptr-read-u64 at 0) -8) p-size))
                    (seq (setq link (+ at 8))
                         (setq at (ptr-read-u64 link 0))))
                  (if (= at 0) 0
                    (seq (ptr-write-u64 link 0 (ptr-read-u64 at 8))
                         (setq block (nlw-gc-split at p-size))))))
             0)
           block)))
      (defun nlw-gc-grow (p-size)
        (let ((bytes (if (< (+ p-size (+ (/ p-size 32) 128)) ,nelisp-wasm-lisp-gc-chunk)
                         ,nelisp-wasm-lisp-gc-chunk
                       (* 8 (/ (+ p-size (+ (/ p-size 32) 128)) 8)))))
          (let ((chunk (alloc-bytes bytes 8)))
            (let ((first (+ chunk (+ 32 (* 8 (+ (/ bytes 512) 1))))))
              (seq (ptr-write-u64 chunk 0 ,(get nelisp-wasm-lisp-gc--chunks))
                   (ptr-write-u64 chunk 8 bytes)
                   (ptr-write-u64 chunk 16 first)
                   (ptr-write-u64 chunk 24 (+ chunk bytes))
                   ,(put nelisp-wasm-lisp-gc--chunks 'chunk)
                   (nlw-gc-release first (- (+ chunk bytes) first)))))))

      ;; The start bitmap.
      (defun nlw-gc-chunk-of (p-w)
        (let ((chunk ,(get nelisp-wasm-lisp-gc--chunks)) (found 0))
          (seq
           (while (if (= chunk 0) 0 (= found 0))
             (seq (if (if (> p-w (ptr-read-u64 chunk 16))
                          (< p-w (ptr-read-u64 chunk 24))
                        0)
                      (setq found chunk)
                    0)
                  (setq chunk (ptr-read-u64 chunk 0))))
           found)))
      (defun nlw-gc-bit (p-chunk p-object p-set)
        (let ((index (/ (- p-object p-chunk) 8)))
          (let ((word (+ p-chunk (+ 32 (* 8 (/ index 64))))) (mask (shl 1 (logand index 63))))
            (if p-set
                (ptr-write-u64 word 0 (logior (ptr-read-u64 word 0) mask))
              (ptr-write-u64 word 0 (logand (ptr-read-u64 word 0) (logxor mask -1)))))))
      (defun nlw-gc-startp (p-chunk p-object)
        (let ((index (/ (- p-object p-chunk) 8)))
          (logand (shr (ptr-read-u64 p-chunk (+ 32 (* 8 (/ index 64)))) (logand index 63)) 1)))

      (defun nlw-alloc (p-n)
        (let ((size (logand (+ p-n 15) -8)))
          (seq
           (if (< size 16) (setq size 16) 0)
           (if (>= ,(get nelisp-wasm-lisp-gc--since) ,nelisp-wasm-lisp-gc-threshold)
               (if (>= ,(get nelisp-wasm-lisp-gc--since) ,(get nelisp-wasm-lisp-gc--live))
                   (nlw-gc-collect)
                 0)
             0)
           (let ((block (nlw-gc-take size)))
             (seq
              (if (= block 0)
                  (seq (nlw-gc-grow size) (setq block (nlw-gc-take size)))
                0)
              ,(put nelisp-wasm-lisp-gc--since
                    `(+ ,(get nelisp-wasm-lisp-gc--since) size))
              (let ((object (+ block 8)) (i 8)
                    (have (ptr-read-u64 block 0)))
                (seq
                 (while (< i have)
                   (seq (ptr-write-u64 block i 0) (setq i (+ i 8))))
                 (nlw-gc-bit (nlw-gc-chunk-of object) object 1)
                 object)))))))

      ;; Marking.
      (defun nlw-gc-mark (p-w)
        (if (= (logand p-w 7) 0)
            (let ((chunk (nlw-gc-chunk-of p-w)))
              (if (= chunk 0) 0
                (if (nlw-gc-startp chunk p-w)
                    (let ((header (ptr-read-u64 (- p-w 8) 0)) (msp ,(get nelisp-wasm-lisp-gc--msp)))
                      (if (= (logand header 1) 0)
                          (seq
                           (ptr-write-u64 (- p-w 8) 0 (logior header 1))
                           (if (< msp ,(/ nelisp-wasm-lisp-gc-mark-bytes 8))
                               (seq (ptr-write-u64 ,(get nelisp-wasm-lisp-gc--mstack) (* 8 msp) p-w)
                                    ,(put nelisp-wasm-lisp-gc--msp '(+ msp 1)))
                             ,(put nelisp-wasm-lisp-gc--overflow 1)))
                        0))
                  0)))
          0))
      (defun nlw-gc-mark-range (p-from p-to)
        (let ((at p-from))
          (while (< at p-to)
            (seq (nlw-gc-mark (ptr-read-u64 at 0))
                 (setq at (+ at 8))))))
      ;; Mark what the object P-O refers to.
      (defun nlw-gc-trace (p-o)
        (let ((type (ptr-read-u64 p-o 0)))
          (if (= type 2) (nlw-gc-mark-range (+ p-o 8) (+ p-o 24))
            (if (= type 1) (nlw-gc-mark-range (+ p-o 8) (+ p-o 32))
              (if (if (= type 4) 1 (if (= type 7) 1 (= type 8)))
                  (nlw-gc-mark-range (+ p-o 16) (+ p-o (+ 16 (* 8 (ptr-read-u64 p-o 8)))))
                (if (= type 5)
                    (nlw-gc-mark-range (+ p-o 24) (+ p-o (+ 24 (* 8 (ptr-read-u64 p-o 16)))))
                  0))))))
      (defun nlw-gc-drain ()
        (while (> ,(get nelisp-wasm-lisp-gc--msp) 0)
          (seq ,(put nelisp-wasm-lisp-gc--msp `(- ,(get nelisp-wasm-lisp-gc--msp) 1))
               (nlw-gc-trace (ptr-read-u64 ,(get nelisp-wasm-lisp-gc--mstack)
                                           (* 8 ,(get nelisp-wasm-lisp-gc--msp)))))))
      (defun nlw-gc-rescan ()
        (let ((chunk ,(get nelisp-wasm-lisp-gc--chunks)))
          (while (> chunk 0)
            (let ((at (ptr-read-u64 chunk 16)) (end (ptr-read-u64 chunk 24)))
              (seq
               (while (< at end)
                 (seq (if (= (logand (ptr-read-u64 at 0) 1) 1)
                          (seq (nlw-gc-trace (+ at 8)) (nlw-gc-drain))
                        0)
                      (setq at (+ at (logand (ptr-read-u64 at 0) -8)))))
               (setq chunk (ptr-read-u64 chunk 0)))))))

      ;; Sweeping: rebuild the free lists, joining adjacent free blocks.
      (defun nlw-gc-sweep-chunk (p-chunk)
        (let ((at (ptr-read-u64 p-chunk 16)) (end (ptr-read-u64 p-chunk 24))
              (run 0) (live 0))
          (seq
           (while (< at end)
             (let ((header (ptr-read-u64 at 0)))
               (let ((size (logand header -8)))
                 (seq
                  (if (= (logand header 1) 1)
                      (seq (if (= run 0) 0 (nlw-gc-release run (- at run)))
                           (setq run 0)
                           (ptr-write-u64 at 0 size)
                           (setq live (+ live size)))
                    (seq (if (= (logand header 2) 0) (nlw-gc-bit p-chunk (+ at 8) 0) 0)
                         (if (= run 0) (setq run at) 0)))
                  (setq at (+ at size))))))
           (if (= run 0) 0 (nlw-gc-release run (- end run)))
           live)))
      (defun nlw-gc-collect ()
        (seq
         ,(put nelisp-wasm-lisp-gc--msp 0)
         ,(put nelisp-wasm-lisp-gc--overflow 0)
         (nlw-gc-mark-range 4096 ,(get nelisp-wasm-lisp-gc--static-end))
         (nlw-gc-mark-range ,(get nelisp-wasm-lisp-gc--base) ,(get nelisp-wasm-lisp-gc--sp))
         (nlw-gc-drain)
         (while ,(get nelisp-wasm-lisp-gc--overflow)
           (seq ,(put nelisp-wasm-lisp-gc--overflow 0)
                (nlw-gc-rescan)))
         (let ((bin 0) (chunk ,(get nelisp-wasm-lisp-gc--chunks)) (live 0))
           (seq
            (while (< bin 256)
              (seq (ptr-write-u64 (+ ,(cell nelisp-wasm-lisp-gc--bins) bin) 0 0)
                   (setq bin (+ bin 8))))
            (while (> chunk 0)
              (seq (setq live (+ live (nlw-gc-sweep-chunk chunk)))
                   (setq chunk (ptr-read-u64 chunk 0))))
            ,(put nelisp-wasm-lisp-gc--live 'live)))
         ,(put nelisp-wasm-lisp-gc--since 0)
         ,(put nelisp-wasm-lisp-gc--count `(+ ,(get nelisp-wasm-lisp-gc--count) 1)))))))

;;; Rooting

(defconst nelisp-wasm-lisp-gc--raw
  '(nlw-alloc nlw-gc-reset nlw-gc-overflow)
  "Functions the rooting pass leaves alone, with every `nlw-gc-' one.")

(defun nelisp-wasm-lisp-gc--internal-p (name)
  (or (memq name nelisp-wasm-lisp-gc--raw)
      (string-prefix-p "nlw-gc-" (symbol-name name))))

(defun nelisp-wasm-lisp-gc--allocates-p (form set)
  "Whether running FORM can allocate, SET holding the functions that can."
  (and (consp form)
       (or (memq (car form) '(call-ptr alloc-bytes))
           (and (symbolp (car form)) (gethash (car form) set))
           (let ((tail form) found)
             (while (and (not found) (consp tail))
               (setq found (nelisp-wasm-lisp-gc--allocates-p (car tail) set))
               (setq tail (cdr tail)))
             found))))

(defun nelisp-wasm-lisp-gc--allocators (defuns)
  "The hash table of the names in DEFUNS that can reach an allocation."
  (let ((set (make-hash-table :test 'eq))
        (changed t))
    (puthash 'nlw-alloc t set)
    (while changed
      (setq changed nil)
      (dolist (defun defuns)
        (let ((name (nth 1 defun)))
          (unless (or (gethash name set) (nelisp-wasm-lisp-gc--internal-p name))
            (when (nelisp-wasm-lisp-gc--allocates-p (nthcdr 3 defun) set)
              (puthash name t set)
              (setq changed t))))))
    set))

(defvar nelisp-wasm-lisp-gc--slots)
(defvar nelisp-wasm-lisp-gc--allocators)
(defvar nelisp-wasm-lisp-gc--cells-address)

(defun nelisp-wasm-lisp-gc--slot ()
  "A new slot: its byte offset in the frame."
  (prog1 (* 8 nelisp-wasm-lisp-gc--slots)
    (setq nelisp-wasm-lisp-gc--slots (1+ nelisp-wasm-lisp-gc--slots))))

(defun nelisp-wasm-lisp-gc--store (slot value)
  `(ptr-write-u64 nlw-fp ,slot ,value))

(defun nelisp-wasm-lisp-gc--state (offset)
  (+ nelisp-wasm-lisp-gc--cells-address offset))

(defun nelisp-wasm-lisp-gc--bind (name value env body)
  "Bind NAME to VALUE, rooted, around BODY, a function of the new ENV."
  (let ((slot (nelisp-wasm-lisp-gc--slot)))
    `(let ((,name ,value))
       (seq ,(nelisp-wasm-lisp-gc--store slot name)
            ,(funcall body (cons (cons name slot) env))))))

(defun nelisp-wasm-lisp-gc--arguments (arguments env build)
  "Call BUILD with ARGUMENTS rewritten, each rooted while later ones allocate."
  (let ((last -1) (i 0))
    (dolist (argument arguments)
      (when (nelisp-wasm-lisp-gc--allocates-p argument nelisp-wasm-lisp-gc--allocators)
        (setq last i))
      (setq i (1+ i)))
    (cl-labels ((next (arguments i done)
                  (if (null arguments)
                      (funcall build (nreverse done))
                    (let ((value (nelisp-wasm-lisp-gc--walk (car arguments) env)))
                      (if (and (< i last) (consp value))
                          (let ((name (intern (format "nlw-gc%d" nelisp-wasm-lisp-gc--slots))))
                            (nelisp-wasm-lisp-gc--bind
                             name value env
                             (lambda (_) (next (cdr arguments) (1+ i) (cons name done)))))
                        (next (cdr arguments) (1+ i) (cons value done)))))))
      (next arguments 0 nil))))

(defun nelisp-wasm-lisp-gc--walk (form env)
  "FORM with its live values kept in the frame; ENV maps names to slots."
  (cl-flet ((walk (form) (nelisp-wasm-lisp-gc--walk form env)))
    (if (not (consp form))
        form
      (pcase form
        (`(let ,bindings . ,body)
         (cl-labels ((next (bindings env)
                       (if bindings
                           (let ((binding (car bindings)))
                             (nelisp-wasm-lisp-gc--bind
                              (car binding)
                              (nelisp-wasm-lisp-gc--walk (cadr binding) env)
                              env (lambda (env) (next (cdr bindings) env))))
                         `(seq ,@(mapcar (lambda (f) (nelisp-wasm-lisp-gc--walk f env))
                                         body)))))
           (next bindings env)))
        (`(setq ,name ,value)
         (let ((slot (cdr (assq name env))))
           (if slot
               `(seq (setq ,name ,(walk value))
                     ,(nelisp-wasm-lisp-gc--store slot name)
                     ,name)
             `(setq ,name ,(walk value)))))
        (`(,(and head (or 'seq 'if 'while)) . ,forms)
         `(,head ,@(mapcar #'walk forms)))
        (`(catch ,tag . ,body)
         ;; The frames of the thrower are gone; take the stack back.
         (let ((slot (nelisp-wasm-lisp-gc--slot)))
           `(let ((nlw-caught (catch ,(walk tag) ,@(mapcar #'walk body))))
              (seq (ptr-write-u64 ,(nelisp-wasm-lisp-gc--state nelisp-wasm-lisp-gc--sp)
                                  0 nlw-frame-end)
                   ,(nelisp-wasm-lisp-gc--store slot 'nlw-caught)
                   nlw-caught))))
        (`(throw ,tag ,value)
         (nelisp-wasm-lisp-gc--arguments
          (list tag value) env
          (lambda (arguments)
            `(throw ,(car arguments)
                    (let ((nlw-thrown ,(cadr arguments)))
                      (seq (ptr-write-u64
                            ,(nelisp-wasm-lisp-gc--state nelisp-wasm-lisp-gc--inflight)
                            0 nlw-thrown)
                           nlw-thrown))))))
        (`(unwind-protect ,body . ,cleanups)
         ;; The value on its way out has no local of this frame: keep the
         ;; thrown one, or the body's, while the cleanups allocate.
         (let ((value (nelisp-wasm-lisp-gc--slot))
               (thrown (nelisp-wasm-lisp-gc--slot))
               (inflight (nelisp-wasm-lisp-gc--state nelisp-wasm-lisp-gc--inflight)))
           `(unwind-protect
                (let ((nlw-value ,(walk body)))
                  (seq ,(nelisp-wasm-lisp-gc--store value 'nlw-value) nlw-value))
              (let ((nlw-keep (ptr-read-u64 ,inflight 0)))
                ;; The deeper frames are dead by now.
                (seq (ptr-write-u64 ,(nelisp-wasm-lisp-gc--state nelisp-wasm-lisp-gc--sp)
                                    0 nlw-frame-end)
                     ,(nelisp-wasm-lisp-gc--store thrown 'nlw-keep)
                     ,@(mapcar #'walk cleanups)
                     (ptr-write-u64 ,inflight 0 nlw-keep))))))
        (`(,(or 'data-blob 'addr-of) . ,_) form)
        (`(,(and head (or 'extern-call 'f64-call)) ,name . ,arguments)
         (nelisp-wasm-lisp-gc--arguments
          arguments env (lambda (arguments) `(,head ,name ,@arguments))))
        (`(alloc-bytes ,size ,_)
         `(nlw-alloc ,(walk size)))
        (`(,head . ,arguments)
         (nelisp-wasm-lisp-gc--arguments
          arguments env (lambda (arguments) `(,head ,@arguments))))))))

(defun nelisp-wasm-lisp-gc--defun (defun)
  "DEFUN with a shadow stack frame."
  (pcase-let ((`(defun ,name ,params . ,body) defun))
    (let* ((nelisp-wasm-lisp-gc--slots 0)
           (env (mapcar (lambda (param) (cons param (nelisp-wasm-lisp-gc--slot))) params))
           (walked (mapcar (lambda (f) (nelisp-wasm-lisp-gc--walk f env)) body))
           (size (* 8 nelisp-wasm-lisp-gc--slots))
           (sp (nelisp-wasm-lisp-gc--state nelisp-wasm-lisp-gc--sp)))
      `(defun ,name ,params
         (let ((nlw-fp (ptr-read-u64 ,sp 0)))
           (let ((nlw-frame-end (+ nlw-fp ,size)))
             (seq
              (if (> nlw-frame-end
                     (ptr-read-u64 ,(nelisp-wasm-lisp-gc--state nelisp-wasm-lisp-gc--limit) 0))
                  (nlw-gc-overflow)
                0)
              ,@(cl-loop for offset from (* 8 (length params)) below size by 8
                         collect (nelisp-wasm-lisp-gc--store offset 0))
              ,@(cl-loop for (param . offset) in env
                         collect (nelisp-wasm-lisp-gc--store offset param))
              (ptr-write-u64 ,sp 0 nlw-frame-end)
              (let ((nlw-result (seq ,@walked)))
                (seq (ptr-write-u64 ,sp 0 nlw-fp) nlw-result)))))))))

(defun nelisp-wasm-lisp-gc-root (defuns cells)
  "DEFUNS with shadow stack frames, the collector's state at CELLS.
Only a function that can reach an allocation gets one.  Every explicit
`alloc-bytes' becomes a call of `nlw-alloc'."
  (let ((nelisp-wasm-lisp-gc--cells-address cells)
        (nelisp-wasm-lisp-gc--allocators (nelisp-wasm-lisp-gc--allocators defuns)))
    (mapcar (lambda (defun)
              (if (and (not (nelisp-wasm-lisp-gc--internal-p (nth 1 defun)))
                       (gethash (nth 1 defun) nelisp-wasm-lisp-gc--allocators))
                  (nelisp-wasm-lisp-gc--defun defun)
                defun))
            defuns)))

(provide 'nelisp-wasm-lisp-gc)

;;; nelisp-wasm-lisp-gc.el ends here
