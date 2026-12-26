;;; nelisp-library-runtime.el --- Runtime variant for embedding libraries -*- lexical-binding: t; -*-

;; Doc 257 step c.  Loaded by scripts/nelisp-standalone-build.el only when
;; NELISP_STANDALONE_LIBRARY is set.  The ordinary runtime is not changed.
;;
;; The variant is linked at `nelisp-library-runtime-base' and shares one
;; page of state, the registry, with the loader of the library (see
;; lisp/nelisp-embed.el).  Minimal native surface clauses 3 and 4: what
;; follows is raw memory access that must work before the first Lisp form
;; and inside the allocator.

;;; Code:

(require 'cl-lib)

(defconst nelisp-library-runtime-base #x1e0000000000
  "Link address of the library runtime.
Neither address space randomization nor the usual allocators use it.")

(defconst nelisp-library-runtime-registry #x1eff00000000
  "Address of the registry, one per process.")

;; Registry words (offsets in bytes).  lisp/nelisp-embed.el uses the same.
;;  32 heap limit     40 heap bytes     48 process id
;;  56 swap code      64 runtime stack pointer word     72 host one
;;  4096 map count, then (address length) pairs.
;; The word `nl_library_registry' holds the address of the registry.  It is
;; zero when this runtime runs as a program, as when its image is baked,
;; and then every helper does the plain system call.

(defconst nelisp-library-runtime-map-count 4096)
(defconst nelisp-library-runtime-map-limit 8000)

(defconst nelisp-library-runtime-helpers
  '(nl_library_record nl_library_mmap nl_library_forget
    nl_library_munmap)
  "Functions that keep their own system calls.")

(defun nelisp-library-runtime-bss-unit (unit)
  "Add the word `nl_library_registry' to the BSS of UNIT and return it.
UNIT is the arena base unit: the prelink proof accepts data targets only
there."
  (let* ((bss (assq 'bss (plist-get unit :sections)))
         (offset (logand (+ (cdr bss) 7) -8)))
    (setcdr bss (+ offset 8))
    (plist-put unit :symbols
               (append (plist-get unit :symbols)
                       (list (nelisp-link-symbol "nl_library_registry" offset
                                                 :section 'bss :bind 'global
                                                 :type 'object))))))

(defun nelisp-library-runtime-forms ()
  "Return the helper unit of the library runtime."
  (let ((count nelisp-library-runtime-map-count)
        (pairs (+ nelisp-library-runtime-map-count 16))
        (limit nelisp-library-runtime-map-limit)
        (registry '(ptr-read-u64 (data-addr nl_library_registry) 0)))
    `(seq
      (defun nl_library_record (r addr len)
        (let ((n (ptr-read-u64 r ,count)) (i 0))
          (seq
           ;; Reuse a slot that an earlier unmap emptied.
           (while (and (< i n) (/= (ptr-read-u64 (+ r (* i 16)) ,(+ pairs 8)) 0))
             (setq i (+ i 1)))
           (if (< i ,limit)
               (seq (ptr-write-u64 (+ r (* i 16)) ,pairs addr)
                    (ptr-write-u64 (+ r (* i 16)) ,(+ pairs 8) len)
                    (if (= i n) (ptr-write-u64 r ,count (+ n 1)) 0))
             0))))
      (defun nl_library_mmap (addr len prot flags fd off)
        (let ((r ,registry))
          (if (= r 0) (syscall-direct 9 addr len prot flags fd off)
            (let ((bound (ptr-read-u64 r 32)) (used (ptr-read-u64 r 40)))
              ;; -12 is ENOMEM: the allocator treats it as any refused request.
              (if (and (> bound 0) (> (+ used len) bound))
                  -12
                (let ((result (syscall-direct 9 addr len prot flags fd off)))
                  (seq
                   (if (and (< result 0) (> result -4096)) 0
                     (seq (ptr-write-u64 r 40 (+ used len))
                          (nl_library_record r result (logand (+ len 4095) -4096))))
                   result)))))))
      (defun nl_library_forget (r lo hi)
        ;; Cut [lo, hi) out of every recorded mapping.
        (let ((i 0) (n (ptr-read-u64 r ,count)))
          (seq
           (while (< i n)
             (let* ((p (+ r (* i 16)))
                    (a (ptr-read-u64 p ,pairs))
                    (l (ptr-read-u64 p ,(+ pairs 8)))
                    (e (+ a l)))
               (seq
                (if (and (> l 0) (< a hi) (> e lo))
                    (seq
                     (ptr-write-u64 p ,(+ pairs 8) (if (< a lo) (- lo a) 0))
                     (if (> e hi) (nl_library_record r hi (- e hi)) 0))
                  0)
                (setq i (+ i 1)))))
           0)))
      (defun nl_library_munmap (addr len)
        (let ((r ,registry)
              (result (syscall-direct 11 addr len 0 0 0 0)))
          (seq
           (if (and (/= r 0) (= result 0))
               (let ((size (logand (+ len 4095) -4096))
                     (used (ptr-read-u64 r 40)))
                 (seq (ptr-write-u64 r 40 (if (> used size) (- used size) 0))
                      (nl_library_forget r addr (+ addr size))))
             0)
           result))))))

(defun nelisp-library-runtime-rewrite (form)
  "Return FORM with its process-wide system calls redirected."
  (cond
   ((not (consp form)) form)
   ((eq (car form) 'quote) form)
   ((and (eq (car form) 'defun)
         (memq (cadr form) nelisp-library-runtime-helpers))
    form)
   ;; The host owns its signal dispositions.
   ((and (eq (car form) 'defun) (eq (cadr form) 'nl_os_sigpipe))
    '(defun nl_os_sigpipe (handler) 0))
   ((and (eq (car form) 'defun) (eq (cadr form) 'nl_os_interpreted_syscall))
    '(defun nl_os_interpreted_syscall (nr a b c d e f)
       (if (= nr 9) (nl_library_mmap a b c d e f)
         (if (= nr 11) (nl_library_munmap a b)
           (syscall-direct nr a b c d e f)))))
   ;; The loader tells where the heap image lies; this runtime never
   ;; carries an application.
   ((and (eq (car form) 'defun) (eq (cadr form) 'nl_boot_application))
    '(defun nl_boot_application (_argv) 0))
   (t
    (let ((form (let (out (tail form))
                  (while (consp tail)
                    (push (nelisp-library-runtime-rewrite (pop tail)) out))
                  (nconc (nreverse out) tail))))
      (pcase form
        (`(syscall-direct 9 . ,args) (cons 'nl_library_mmap args))
        (`(syscall-direct 11 ,a ,b . ,_) (list 'nl_library_munmap a b))
        (_ form))))))

(provide 'nelisp-library-runtime)
;;; nelisp-library-runtime.el ends here
