;;; nelisp-embed.el --- Libraries that contain the complete runtime -*- lexical-binding: t; -*-

;; Doc 257 step c, docs/embedding.org.  `nelisp-embed-make' writes a shared
;; library, a static library, a C header and a pkg-config file.  Each
;; holds the runtime of scripts/nelisp-library-runtime.el, its heap image,
;; the Lisp files of the library and a loader.
;;
;; The loader is written in the Lisp of the AOT compiler.  It maps the
;; runtime at its link address, gives it a stack of its own and switches
;; to it for each request.  All Lisp values therefore lie on that one
;; stack, whichever thread of the program calls, and the collector finds
;; them.  Calls are serialized by a recursive mutex.

;;; Code:

(require 'cl-lib)
(require 'nelisp-library)
(require 'nelisp-library-interface)

(defconst nelisp-embed-abi 1
  "Version of the C interface and of the layout of the registry.")

(defconst nelisp-embed-registry #x1eff00000000
  "Address of the registry that the libraries of one process share.")

(defconst nelisp-embed--registry-size 262144)
(defconst nelisp-embed--magic #x315244424d454c4e) ; "NLEMBDR1"
(defconst nelisp-embed--stack-size (* 256 1024 1024))

(defconst nelisp-embed--status
  '((ok . 0) (signal . 1) (throw . 2) (exit . 3) (state . 4)
    (argument . 5) (memory . 6) (image . 7) (version . 8))
  "Status codes of the C interface.")

;; Pairs (NAME . OFFSET) of the registry words that only the loader uses.
;; The words below 160 are listed in lisp/nelisp-embed-serve.el and
;; scripts/nelisp-library-runtime.el.
(defconst nelisp-embed--words
  '((limit . 32) (used . 40) (pid . 48) (swap . 56) (coro . 64) (host . 72)
    (message . 80) (malloc . 88) (free . 96) (cb-function . 104)
    (cb-user . 112) (cb-values . 120) (cb-count . 128) (cb-status . 136)
    (magic . 160) (digest . 168) (state . 176) (users . 184) (depth . 192)
    (shutting . 200) (key . 208) (stack . 216) (stub . 224) (segments . 232)
    (mutex . 512) (map-count . 4096) (map-pairs . 4112)))

(defun nelisp-embed--at (name)
  "Return the form for the address of the registry word NAME."
  (+ nelisp-embed-registry (cdr (assq name nelisp-embed--words))))

;;; The loader

(defun nelisp-embed--bytes (name string)
  "Return a data blob NAME that holds STRING and a NUL."
  `(data-blob ,name ,(concat (encode-coding-string string 'utf-8) (string 0)) data))

(defconst nelisp-embed--swap-code
  ;; push rbp,rbx,r12,r13,r14,r15; mov [rdi],rsp; mov rsp,[rsi];
  ;; pop r15,r14,r13,r12,rbx,rbp; mov rax,rdx; ret
  (unibyte-string #x55 #x53 #x41 #x54 #x41 #x55 #x41 #x56 #x41 #x57
                  #x48 #x89 #x27 #x48 #x8b #x26
                  #x41 #x5f #x41 #x5e #x41 #x5d #x41 #x5c #x5b #x5d
                  #x48 #x89 #xd0 #xc3)
  "swap(SAVE, LOAD, VALUE): change the stack and return VALUE there.")

(defconst nelisp-embed--imports
  '(("libc.so.6" mmap munmap mprotect open close read lseek memcpy strlen
     malloc free getpid sched_yield dlsym
     pthread_mutexattr_init pthread_mutexattr_settype pthread_mutex_init
     pthread_mutex_lock pthread_mutex_unlock pthread_key_create
     pthread_getspecific pthread_setspecific))
  "Functions of the C library that the loader calls.")

(defun nelisp-embed--status (name)
  (cdr (assq name nelisp-embed--status)))

(defun nelisp-embed--loader-forms (prefix digest)
  "Return the loader of the library whose C names start with PREFIX.
DIGEST tells two builds of the runtime apart."
  (let* ((r nelisp-embed-registry)
         (public (lambda (name) (intern (format "%s_%s" prefix name))))
         (strings
          '((nle_s_maps . "/proc/self/maps")
            (nle_s_fd . "/proc/self/fd/")
            (nle_s_argv0 . "nelisp")
            (nle_s_cold . "--cold-load-from")
            (nle_s_eval . "--eval")
            (nle_s_environ . "environ")
            (nle_s_malloc . "malloc")
            (nle_s_free . "free")
            (nle_e_empty . "")
            (nle_e_init . "the library is not initialized")
            (nle_e_shutdown . "the runtime is shutting down")
            (nle_e_inside . "shutdown inside a callback")
            (nle_e_dead . "the runtime has ended and cannot be used again")
            (nle_e_version . "another library in this process holds a runtime of a different version")
            (nle_e_self . "cannot find or open the file of the library")
            (nle_e_range . "the address range of the runtime is already in use in this process")
            (nle_e_memory . "out of memory")
            (nle_e_image . "cannot open the heap image")
            (nle_e_ended . "the runtime ran out of memory or stopped"))))
    `(,@(mapcar (lambda (s) (nelisp-embed--bytes (car s) (cdr s))) strings)
      (data-blob nle_swap_code ,(concat nelisp-embed--swap-code (make-string 2 0)) data)
      (data-blob nle_own ,(make-string 8 0) data)

      ;; The compiler guards a 64-bit read for a Lisp String address, which
      ;; the loader never has.
      (defun nl_string_read64 (string offset) 0)

      ;; Text of the last failed call of this thread.
      (defun nle_set_message (text)
        (let* ((key (ptr-read-u64 ,(nelisp-embed--at 'key) 0))
               (old (extern-call pthread_getspecific key)))
          (seq (if (= old 0) 0 (extern-call free old))
               (extern-call pthread_setspecific key text))))
      (defun nle_fail (status text)
        (let* ((size (extern-call strlen text))
               (copy (extern-call malloc (+ size 1))))
          (seq (if (= copy 0) 0
                 (seq (extern-call memcpy copy text (+ size 1))
                      (nle_set_message copy)))
               status)))

      ;; The registry is one page set at a fixed address.
      (defun nle_registry_new (p)
        (let ((attr (extern-call malloc 64)))
          (seq
           (extern-call pthread_mutexattr_init attr)
           (extern-call pthread_mutexattr_settype attr 1) ; recursive
           (extern-call pthread_mutex_init ,(nelisp-embed--at 'mutex) attr)
           (extern-call free attr)
           (extern-call pthread_key_create ,(nelisp-embed--at 'key) 0)
           (ptr-write-u64 ,(nelisp-embed--at 'magic) 0 ,nelisp-embed--magic)
           1)))
      (defun nle_registry ()
        ;; MAP_PRIVATE | MAP_ANONYMOUS | MAP_FIXED_NOREPLACE
        (let ((p (extern-call mmap ,r ,nelisp-embed--registry-size 3 #x100022 -1 0)))
          (if (= p ,r) (seq (nle_registry_new p) p)
            ;; Another thread or library made it, or the address is taken.
            (seq
             (if (= p -1) 0 (extern-call munmap p ,nelisp-embed--registry-size))
             (while (/= (ptr-read-u64 ,(nelisp-embed--at 'magic) 0) ,nelisp-embed--magic)
               (extern-call sched_yield))
             ,r))))

      (defun nle_open (path)
        ;; `open' returns a C int: extend its sign.
        (sar (shl (extern-call open path 0) 32) 32))

      ;; Where this library is: its path and the file offset of ADDRESS.
      (defun nle_hex_digit (c)
        (if (and (>= c 48) (<= c 57)) (- c 48)
          (if (and (>= c 97) (<= c 102)) (- c 87) -1)))
      (defun nle_hex (p out)
        ;; Store the number at P in OUT and return the address after it.
        (let ((value 0))
          (seq
           (while (>= (nle_hex_digit (heap-read-u8 p 0)) 0)
             (seq (setq value (+ (* value 16) (nle_hex_digit (heap-read-u8 p 0))))
                  (setq p (+ p 1))))
           (ptr-write-u64 out 0 value)
           p)))
      (defun nle_skip (p c)
        (seq (while (and (/= (heap-read-u8 p 0) c) (/= (heap-read-u8 p 0) 0))
               (setq p (+ p 1)))
             (if (= (heap-read-u8 p 0) 0) p (+ p 1))))
      (defun nle_line (line address out)
        ;; START-END PERMS OFFSET DEV INODE PATH.  OUT receives the path
        ;; address and the file offset of ADDRESS.
        (let* ((p (nle_hex line out))
               (start (ptr-read-u64 out 0))
               (q (nle_hex (+ p 1) out))
               (end (ptr-read-u64 out 0)))
          (if (or (< address start) (>= address end)) 0
            (let ((o (nle_hex (nle_skip (+ q 1) 32) out)))
              (let ((offset (ptr-read-u64 out 0))
                    (path (nle_skip (nle_skip (nle_skip o 32) 32) 32)))
                (seq
                 (while (= (heap-read-u8 path 0) 32) (setq path (+ path 1)))
                 (ptr-write-u64 out 0 path)
                 (ptr-write-u64 out 8 (+ offset (- address start)))
                 1))))))
      (defun nle_read_all (fd buffer size)
        (let ((total 0) (more 1))
          (seq
           (while (= more 1)
             (let ((n (extern-call read fd (+ buffer total) (- size total))))
               (if (> n 0) (setq total (+ total n)) (setq more 0))))
           total)))
      (defun nle_find (address out)
        ;; The buffer stays allocated while the caller uses the path.
        (let* ((buffer (extern-call malloc 4194305))
               (fd (nle_open (data-addr nle_s_maps)))
               (n (if (< fd 0) 0 (nle_read_all fd buffer 4194304)))
               (p buffer) (found 0))
          (seq
           (if (< fd 0) 0 (extern-call close fd))
           (ptr-write-u8 buffer n 0)
           (while (and (= found 0) (< p (+ buffer n)))
             (let ((next (nle_skip p 10)))
               (seq
                (ptr-write-u8 (- next 1) 0 0)
                (setq found (nle_line p address out))
                (setq p next))))
           (if (= found 0) (seq (extern-call free buffer) 0) buffer))))

      ;; Map the runtime.  PAYLOAD begins with the words of `nelisp-embed--payload'.
      (defun nle_map_segment (phdr base fd offset)
        ;; BASE is the runtime file in memory, OFFSET its place in the file.
        (let* ((flags (heap-read-u32 phdr 4))
               (from (ptr-read-u64 phdr 8))
               (vaddr (ptr-read-u64 phdr 16))
               (filesz (ptr-read-u64 phdr 32))
               (memsz (ptr-read-u64 phdr 40))
               (start (logand vaddr -4096))
               (delta (- vaddr start))
               (length (logand (+ delta memsz 4095) -4096))
               (prot (logior (if (= (logand flags 4) 0) 0 1)
                             (logior (if (= (logand flags 2) 0) 0 2)
                                     (if (= (logand flags 1) 0) 0 4))))
               (p (extern-call mmap start length 3 #x100022 -1 0))
               (at (+ offset (- from delta)))
               (size (logand (+ delta filesz 4095) -4096)))
          (if (/= p start)
              (seq (if (= p -1) 0 (extern-call munmap p length)) 0)
            (seq
             (if (= filesz 0) 0
               ;; MAP_PRIVATE | MAP_FIXED over the reservation
               (if (and (= (logand at 4095) 0) (= memsz filesz))
                   (extern-call mmap start size 3 18 fd at)
                 (extern-call memcpy vaddr (+ base from) filesz)))
             (extern-call mprotect start length prot)
             length))))
      (defun nle_map_runtime (payload fd offset)
        (let* ((file (+ payload (ptr-read-u64 payload 16)))
               (phdrs (+ file (ptr-read-u64 file 32)))
               (count (logior (heap-read-u8 file 56) (shl (heap-read-u8 file 57) 8)))
               (at (+ offset (ptr-read-u64 payload 16)))
               (i 0) (n 0) (ok 1))
          (seq
           (while (and (= ok 1) (< i count))
             (let ((phdr (+ phdrs (* i 56))))
               (seq
                (if (= (heap-read-u32 phdr 0) 1)
                    (let ((length (nle_map_segment phdr file fd at)))
                      (if (= length 0) (setq ok 0)
                        (seq (ptr-write-u64 (+ ,(nelisp-embed--at 'segments) (* n 16)) 0
                                            (logand (ptr-read-u64 phdr 16) -4096))
                             (ptr-write-u64 (+ ,(nelisp-embed--at 'segments) (* n 16)) 8
                                            length)
                             (setq n (+ n 1)))))
                  0)
                (setq i (+ i 1)))))
           ok)))

      ;; Unmap all that the runtime holds.  The registry page stays.
      (defun nle_unmap_pairs (pairs count)
        (let ((i 0))
          (seq
           (while (< i count)
             (let ((a (ptr-read-u64 (+ pairs (* i 16)) 0))
                   (l (ptr-read-u64 (+ pairs (* i 16)) 8)))
               (seq (if (> l 0) (extern-call munmap a l) 0)
                    (ptr-write-u64 (+ pairs (* i 16)) 8 0)
                    (setq i (+ i 1)))))
           0)))
      (defun nle_unmap ()
        (let ((stack (ptr-read-u64 ,(nelisp-embed--at 'stack) 0))
              (stub (ptr-read-u64 ,(nelisp-embed--at 'stub) 0)))
          (seq
           (nle_unmap_pairs ,(nelisp-embed--at 'map-pairs)
                            (ptr-read-u64 ,(nelisp-embed--at 'map-count) 0))
           (ptr-write-u64 ,(nelisp-embed--at 'map-count) 0 0)
           (nle_unmap_pairs ,(nelisp-embed--at 'segments) 4)
           (if (= stack 0) 0 (extern-call munmap stack ,nelisp-embed--stack-size))
           (if (= stub 0) 0 (extern-call munmap stub 4096))
           (ptr-write-u64 ,(nelisp-embed--at 'stack) 0 0)
           (ptr-write-u64 ,(nelisp-embed--at 'stub) 0 0)
           (ptr-write-u64 ,(nelisp-embed--at 'used) 0 0)
           0)))

      ;; The first stack of the runtime, as the kernel would make it.
      (defun nle_fd_path (out fd)
        (seq
         (extern-call memcpy out (data-addr nle_s_fd) 14)
         (let ((digits 1) (n fd))
           (seq
            (while (>= n 10) (seq (setq n (/ n 10)) (setq digits (+ digits 1))))
            (ptr-write-u8 out (+ 14 digits) 0)
            (setq n fd)
            (while (> digits 0)
              (seq (setq digits (- digits 1))
                   (ptr-write-u8 out (+ 14 digits) (+ 48 (mod n 10)))
                   (setq n (/ n 10))))
            out))))
      (defun nle_environ ()
        (let ((p (extern-call dlsym 0 (data-addr nle_s_environ))))
          (if (= p 0) 0 (ptr-read-u64 p 0))))
      (defun nle_count (envp)
        (let ((n 0))
          (seq (if (= envp 0) 0
                 (while (/= (ptr-read-u64 envp (* n 8)) 0) (setq n (+ n 1))))
               n)))
      (defun nle_stack (top image text entry)
        ;; IMAGE is the path of the image file, TEXT the start form.
        (let* ((envp (nle_environ))
               (count (nle_count envp))
               (sp (logand (- top (+ 4352 (* 8 (+ count 12)))) -16))
               (i 0))
          (seq
           (ptr-write-u64 sp 0 5)
           (ptr-write-u64 sp 8 (data-addr nle_s_argv0))
           (ptr-write-u64 sp 16 (data-addr nle_s_cold))
           (ptr-write-u64 sp 24 image)
           (ptr-write-u64 sp 32 (data-addr nle_s_eval))
           (ptr-write-u64 sp 40 text)
           (ptr-write-u64 sp 48 0)
           (while (< i count)
             (seq (ptr-write-u64 (+ sp 56) (* i 8) (ptr-read-u64 envp (* i 8)))
                  (setq i (+ i 1))))
           (ptr-write-u64 (+ sp 56) (* count 8) 0)
           (ptr-write-u64 (+ sp 64) (* count 8) 0)
           (ptr-write-u64 (+ sp 72) (* count 8) 0)
           ;; The frame that the first switch pops: six registers, entry.
           (ptr-write-u64 (- sp 56) 0 0) (ptr-write-u64 (- sp 48) 0 0)
           (ptr-write-u64 (- sp 40) 0 0) (ptr-write-u64 (- sp 32) 0 0)
           (ptr-write-u64 (- sp 24) 0 0) (ptr-write-u64 (- sp 16) 0 0)
           (ptr-write-u64 (- sp 8) 0 entry)
           (ptr-write-u64 ,(nelisp-embed--at 'coro) 0 (- sp 56))
           sp)))

      (defun nle_switch (request)
        (call-ptr (ptr-read-u64 ,(nelisp-embed--at 'swap) 0)
                  ,(nelisp-embed--at 'host) ,(nelisp-embed--at 'coro) request))

      ;; Run REQUEST, and the callbacks that it makes, until a status.
      (defun nle_ended (value)
        (seq (ptr-write-u64 ,(nelisp-embed--at 'state) 0 2)
             (nle_fail ,(nelisp-embed--status 'memory) (data-addr nle_e_ended))))
      (defun nle_callback ()
        (let ((values (ptr-read-u64 ,(nelisp-embed--at 'cb-values) 0))
              (count (ptr-read-u64 ,(nelisp-embed--at 'cb-count) 0)))
          (ptr-write-u64
           ,(nelisp-embed--at 'cb-status) 0
           (logand (call-ptr (ptr-read-u64 ,(nelisp-embed--at 'cb-function) 0)
                             (ptr-read-u64 ,(nelisp-embed--at 'cb-user) 0)
                             values count (+ values (* 32 count)))
                   4294967295))))
      (defun nle_take_message ()
        (let ((text (ptr-read-u64 ,(nelisp-embed--at 'message) 0)))
          (if (= text 0) 0
            (seq (nle_set_message text)
                 (ptr-write-u64 ,(nelisp-embed--at 'message) 0 0)))))
      (defun nle_run (request)
        (let ((value (nle_switch request))
              (done (extern-call malloc 48)))
          (seq
           (ptr-write-u64 done 0 5)
           (while (= value 100)
             (seq (nle_callback)
                  (setq value (nle_switch done))))
           (extern-call free done)
           (if (< value 0) (nle_ended value)
             (seq (if (= value 0) 0 (nle_take_message))
                  value)))))
      (defun nle_request (operation name arguments count result)
        (let ((q (extern-call malloc 48)))
          (if (= q 0) (nle_fail ,(nelisp-embed--status 'memory) (data-addr nle_e_memory))
            (seq
             (ptr-write-u64 q 0 operation)
             (ptr-write-u64 q 8 name)
             (ptr-write-u64 q 16 arguments)
             (ptr-write-u64 q 24 count)
             (ptr-write-u64 q 32 result)
             (ptr-write-u64 q 40 (if (= operation 1) (extern-call strlen name) 0))
             (ptr-write-u64 ,(nelisp-embed--at 'depth) 0
                            (+ (ptr-read-u64 ,(nelisp-embed--at 'depth) 0) 1))
             (let ((status (nle_run q)))
               (seq
                (ptr-write-u64 ,(nelisp-embed--at 'depth) 0
                               (- (ptr-read-u64 ,(nelisp-embed--at 'depth) 0) 1))
                (extern-call free q)
                status))))))

      ;; Start the runtime.  OPTIONS may be zero.
      (defun nle_option (options at)
        (if (= options 0) 0
          (if (< (ptr-read-u64 options 0) (+ at 8)) 0 (ptr-read-u64 options at))))
      (defun nle_boot (payload image_path image_fd limit)
        ;; The image words, the helpers and the first switch.
        (let* ((stack (extern-call mmap 0 ,nelisp-embed--stack-size 3 #x4022 -1 0))
               (stub (extern-call mmap 0 4096 3 34 -1 0)))
          (if (or (= stack -1) (= stub -1))
              (nle_fail ,(nelisp-embed--status 'memory) (data-addr nle_e_memory))
            (seq
             (ptr-write-u64 ,(nelisp-embed--at 'stack) 0 stack)
             (ptr-write-u64 ,(nelisp-embed--at 'stub) 0 stub)
             (extern-call memcpy stub (data-addr nle_swap_code) 32)
             (extern-call mprotect stub 4096 5)
             (ptr-write-u64 ,(nelisp-embed--at 'swap) 0 stub)
             (ptr-write-u64 ,(nelisp-embed--at 'limit) 0 limit)
             (ptr-write-u64 ,(nelisp-embed--at 'pid) 0 (extern-call getpid))
             (ptr-write-u64 ,(nelisp-embed--at 'malloc) 0
                            (extern-call dlsym 0 (data-addr nle_s_malloc)))
             (ptr-write-u64 ,(nelisp-embed--at 'free) 0
                            (extern-call dlsym 0 (data-addr nle_s_free)))
             (ptr-write-u64 (ptr-read-u64 payload 80) 0 ,r)
             (let ((top (+ stack (- ,nelisp-embed--stack-size 64))))
               (seq
                (nle_fd_path (- top 64) image_fd)
                (nle_stack (- top 64) (- top 64)
                           (+ payload (ptr-read-u64 payload 48))
                           (ptr-read-u64 payload 96))
                (let ((status (nle_switch 0)))
                  (if (= status 0) 0
                    (nle_fail ,(nelisp-embed--status 'image)
                              (data-addr nle_e_image))))))))))
      (defun nle_start (payload options)
        (let* ((out (extern-call malloc 16))
               (maps (nle_find payload out)))
          (if (= maps 0)
              (seq (extern-call free out)
                   (nle_fail ,(nelisp-embed--status 'image) (data-addr nle_e_self)))
            (let* ((offset (ptr-read-u64 out 8))
                   (fd (nle_open (ptr-read-u64 out 0)))
                   (given (nle_option options 8)))
              (seq
               (extern-call free out)
               (extern-call free maps)
               (if (< fd 0)
                   (nle_fail ,(nelisp-embed--status 'image) (data-addr nle_e_self))
                 (if (= (nle_map_runtime payload fd offset) 0)
                     (seq (extern-call close fd) (nle_unmap)
                          (nle_fail ,(nelisp-embed--status 'image)
                                    (data-addr nle_e_range)))
                   (nle_start_image payload given fd offset
                                    (nle_option options 16)))))))))
      (defun nle_start_image (payload given fd offset limit)
        (let* ((image_fd (if (= given 0) fd (nle_open given)))
               (state (ptr-read-u64 payload 88)))
          (if (< image_fd 0)
              (seq (extern-call close fd) (nle_unmap)
                   (nle_fail ,(nelisp-embed--status 'image) (data-addr nle_e_image)))
            (seq
             (ptr-write-u64 (+ state 112) 0
                            (if (= given 0) (+ offset (ptr-read-u64 payload 32)) 0))
             (ptr-write-u64 (+ state 120) 0
                            (if (= given 0) (ptr-read-u64 payload 40)
                              (extern-call lseek image_fd 0 2)))
             (extern-call lseek image_fd 0 0)
             (let ((status (nle_boot payload given image_fd limit)))
               (seq
                (if (= given 0) 0 (extern-call close image_fd))
                (extern-call close fd)
                (if (= status 0) (ptr-write-u64 ,(nelisp-embed--at 'state) 0 1)
                  (nle_unmap))
                status))))))

      (defun nle_lock ()
        (extern-call pthread_mutex_lock ,(nelisp-embed--at 'mutex)))
      (defun nle_unlock (status)
        (seq (extern-call pthread_mutex_unlock ,(nelisp-embed--at 'mutex))
             status))
      (defun nle_join (payload)
        ;; Load the Lisp files of this library into the running runtime.
        (let ((status (nle_request 2 (+ payload (ptr-read-u64 payload 64))
                                   0 (ptr-read-u64 payload 72) 0)))
          (seq
           (if (= status 0)
               (seq (ptr-write-u64 (data-addr nle_own) 0 1)
                    (ptr-write-u64 ,(nelisp-embed--at 'users) 0
                                   (+ (ptr-read-u64 ,(nelisp-embed--at 'users) 0) 1)))
             0)
           status)))
      (defun nle_init_locked (options payload)
        (let ((state (ptr-read-u64 ,(nelisp-embed--at 'state) 0)))
          (if (= state 2)
              (nle_fail ,(nelisp-embed--status 'state) (data-addr nle_e_dead))
            (if (= state 0)
                (let ((status (nle_start payload options)))
                  (if (= status 0)
                      (seq (ptr-write-u64 ,(nelisp-embed--at 'digest) 0 ,digest)
                           (nle_join payload))
                    status))
              (if (/= (ptr-read-u64 ,(nelisp-embed--at 'digest) 0) ,digest)
                  (nle_fail ,(nelisp-embed--status 'version) (data-addr nle_e_version))
                (nle_join payload))))))

      (defun ,(funcall public "init") (options)
        (if (/= (nle_registry) ,r) ,(nelisp-embed--status 'memory)
          (seq
           (nle_lock)
           (nle_unlock
            (if (= (ptr-read-u64 (data-addr nle_own) 0) 1) 0
              (nle_init_locked options (data-addr nle_payload)))))))
      (defun ,(funcall public "call") (name arguments count result)
        (if (= (ptr-read-u64 (data-addr nle_own) 0) 0)
            ,(nelisp-embed--status 'state)
          (if (= (ptr-read-u64 ,(nelisp-embed--at 'shutting) 0) 1)
              (nle_fail ,(nelisp-embed--status 'state) (data-addr nle_e_shutdown))
            (seq
             (nle_lock)
             (nle_unlock
              (if (/= (ptr-read-u64 ,(nelisp-embed--at 'state) 0) 1)
                  (nle_fail ,(nelisp-embed--status 'state) (data-addr nle_e_dead))
                (nle_request 1 name arguments count result)))))))
      (defun nle_stop ()
        (seq
         (ptr-write-u64 ,(nelisp-embed--at 'shutting) 0 1)
         (nle_request 3 0 0 0 0)
         (nle_unmap)
         (ptr-write-u64 ,(nelisp-embed--at 'state) 0 0)
         (ptr-write-u64 ,(nelisp-embed--at 'shutting) 0 0)
         0))
      (defun nle_shutdown_locked ()
        (if (> (ptr-read-u64 ,(nelisp-embed--at 'depth) 0) 0)
            (nle_fail ,(nelisp-embed--status 'state) (data-addr nle_e_inside))
          (let ((users (- (ptr-read-u64 ,(nelisp-embed--at 'users) 0) 1)))
            (seq
             (ptr-write-u64 (data-addr nle_own) 0 0)
             (ptr-write-u64 ,(nelisp-embed--at 'users) 0 users)
             (if (and (= users 0) (= (ptr-read-u64 ,(nelisp-embed--at 'state) 0) 1))
                 (nle_stop)
               0)))))
      (defun ,(funcall public "shutdown") ()
        (if (= (ptr-read-u64 (data-addr nle_own) 0) 0)
            ,(nelisp-embed--status 'state)
          (seq (nle_lock) (nle_unlock (nle_shutdown_locked)))))
      (defun ,(funcall public "last_error") ()
        (if (/= (ptr-read-u64 ,(nelisp-embed--at 'magic) 0) 0)
            (let ((text (extern-call pthread_getspecific
                                     (ptr-read-u64 ,(nelisp-embed--at 'key) 0))))
              (if (= text 0) (data-addr nle_e_empty) text))
          (data-addr nle_e_empty)))
      (defun nle_free_value (value)
        (let ((type (ptr-read-u64 value 0))
              (data (ptr-read-u64 value 16))
              (size (ptr-read-u64 value 24))
              (i 0))
          (seq
           (if (= type 6)
               (while (< i size)
                 (seq (nle_free_value (+ data (* i 32)))
                      (setq i (+ i 1))))
             0)
           (if (or (= type 4) (or (= type 5) (= type 6))) (extern-call free data) 0)
           (ptr-write-u64 value 0 0)
           (ptr-write-u64 value 16 0)
           (ptr-write-u64 value 24 0)
           0)))
      (defun ,(funcall public "free") (value)
        (nle_free_value value))
      (defun ,(funcall public "release") (handle)
        (if (or (= (ptr-read-u64 (data-addr nle_own) 0) 0)
                (/= (ptr-read-u64 handle 0) 7))
            ,(nelisp-embed--status 'argument)
          (seq (nle_lock)
               (nle_unlock (nle_request 4 0 handle 0 0))))))))

(defun nelisp-embed--exports (prefix)
  (cl-loop for (name types return) in
           '(("init" (pointer) i32) ("call" (pointer pointer u64 pointer) i32)
             ("shutdown" nil i32) ("last_error" nil pointer)
             ("free" (pointer) i32) ("release" (pointer) i32))
           for public = (format "%s_%s" prefix name)
           collect (list :name public :function (intern public)
                         :args types :return return)))

;;; The payload

(defun nelisp-embed--file (path)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((coding-system-for-read 'no-conversion))
      (insert-file-contents-literally (expand-file-name path)))
    (buffer-string)))

(defun nelisp-embed--le (bytes at size)
  (let ((n 0))
    (dotimes (i size n)
      (setq n (logior n (ash (aref bytes (+ at i)) (* 8 i)))))))

(defun nelisp-embed--symbols (elf names)
  "Return the addresses of the symbols NAMES of the ELF file ELF."
  (let* ((shoff (nelisp-embed--le elf 40 8))
         (shnum (nelisp-embed--le elf 60 2))
         (found (make-hash-table :test 'equal)))
    (dotimes (i shnum)
      (let ((s (+ shoff (* i 64))))
        (when (= (nelisp-embed--le elf (+ s 4) 4) 2) ; SHT_SYMTAB
          (let* ((off (nelisp-embed--le elf (+ s 24) 8))
                 (size (nelisp-embed--le elf (+ s 32) 8))
                 (strings (nelisp-embed--le
                           elf (+ shoff (* (nelisp-embed--le elf (+ s 40) 4) 64) 24) 8))
                 (at off))
            (while (< at (+ off size))
              (let* ((name-at (+ strings (nelisp-embed--le elf at 4)))
                     (end name-at))
                (while (/= (aref elf end) 0) (setq end (1+ end)))
                (let ((name (substring elf name-at end)))
                  (when (member name names)
                    (puthash name (nelisp-embed--le elf (+ at 8) 8) found))))
              (setq at (+ at 24)))))))
    (mapcar (lambda (name)
              (or (gethash name found)
                  (error "%s lacks the symbol %s: build it with NELISP_STANDALONE_LIBRARY=1"
                         "The runtime" name)))
            names)))

(defun nelisp-embed--word64 (n)
  (let ((s (make-string 8 0)))
    (dotimes (i 8 (string-as-unibyte s))
      (aset s i (logand (ash n (* -8 i)) 255)))))

(defun nelisp-embed--pad (string)
  "Return STRING filled with zeros to a multiple of 4096 bytes."
  (concat string (make-string (% (- 4096 (% (length string) 4096)) 4096) 0)))

(defun nelisp-embed--payload (runtime image serve application)
  "Return the payload and the digest of the runtime.
RUNTIME and IMAGE are file contents, SERVE and APPLICATION Lisp text."
  (let* ((serve (concat (encode-coding-string
                         (format "(progn %s\n(nelisp-embed--serve %d))"
                                 serve nelisp-embed-registry)
                         'utf-8)
                        (string 0)))
         (app (encode-coding-string application 'utf-8))
         (parts (list (nelisp-embed--pad runtime) (nelisp-embed--pad image)
                      (nelisp-embed--pad serve) (nelisp-embed--pad (concat app (string 0)))))
         (at 4096) offsets)
    (dolist (part parts)
      (push at offsets)
      (setq at (+ at (length part))))
    (setq offsets (nreverse offsets))
    (pcase-let*
        ((`(,registry ,state ,entry)
          (nelisp-embed--symbols runtime '("nl_library_registry" "nl_float_state" "_start")))
         (digest (string-to-number
                  (substring (secure-hash 'sha256 (concat (secure-hash 'sha256 runtime)
                                                          (secure-hash 'sha256 image)
                                                          serve
                                                          (number-to-string nelisp-embed-abi)))
                             0 15)
                  16))
         (header (concat
                  "NLEMBED1"
                  (nelisp-embed--word64 at)
                  (nelisp-embed--word64 (nth 0 offsets)) (nelisp-embed--word64 (length runtime))
                  (nelisp-embed--word64 (nth 1 offsets)) (nelisp-embed--word64 (length image))
                  (nelisp-embed--word64 (nth 2 offsets)) (nelisp-embed--word64 (length serve))
                  (nelisp-embed--word64 (nth 3 offsets)) (nelisp-embed--word64 (length app))
                  (nelisp-embed--word64 registry)
                  (nelisp-embed--word64 state)
                  (nelisp-embed--word64 entry))))
      (cons (apply #'concat (nelisp-embed--pad header) parts) digest))))

;;; The files

(defun nelisp-embed--header (name prefix version)
  "Return the C header of the library NAME."
  (let ((guard (upcase (replace-regexp-in-string "[^A-Za-z0-9]" "_" name)))
        (u (upcase prefix)))
    (concat
     (format "/* %s %s, written by NeLisp. */\n#ifndef %s_H\n#define %s_H\n" name version guard guard)
     "#include <stddef.h>\n#include <stdint.h>\n#include <string.h>\n\n"
     "#ifdef __cplusplus\nextern \"C\" {\n#endif\n\n"
     (mapconcat (lambda (s) (format "#define %s_%s %d\n" u (upcase (symbol-name (car s))) (cdr s)))
                nelisp-embed--status "")
     "\n/* Types of a value. */\n"
     (let ((n -1))
       (mapconcat (lambda (type) (format "#define %s_TYPE_%s %d\n" u type (setq n (1+ n))))
                  '("NIL" "T" "INTEGER" "FLOAT" "STRING" "BYTES" "VECTOR" "HANDLE" "CALLBACK") ""))
     (format "
typedef struct %s_value {
    int64_t type;
    union { int64_t integer; double real; } u;  /* handle number, callback */
    void *data;       /* string, bytes, vector items, callback user data */
    size_t size;      /* bytes of a string, items of a vector */
} %s_value;

typedef struct %s_options {
    size_t size;            /* sizeof (%s_options) */
    const char *image;      /* a heap image file, or NULL for the built-in one */
    size_t heap_limit;      /* bytes that the runtime may map, or 0 */
} %s_options;

/* A function of the program that Lisp calls.  It returns 0, or another
   number, which Lisp signals as an error.  RESULT is nil at entry; memory
   that it points to stays the property of the callback and must remain
   valid until the outer call returns.  ARGUMENTS belong to the library. */
typedef int (*%s_callback) (void *user, const %s_value *arguments,
                            size_t count, %s_value *result);

int %s_init (const %s_options *options);      /* options may be NULL */
/* Call the Lisp function NAME.  The arguments are read only during the
   call.  Free the result with %s_free. */
int %s_call (const char *name, const %s_value *arguments, size_t count,
             %s_value *result);
int %s_shutdown (void);
const char *%s_last_error (void);   /* of this thread, valid until its next call */
int %s_free (%s_value *value);      /* strings, bytes and vectors of a result */
int %s_release (%s_value *value);   /* a handle of a result */

static inline %s_value %s_nil (void)
{ %s_value v; memset (&v, 0, sizeof v); return v; }
static inline %s_value %s_integer (int64_t i)
{ %s_value v = %s_nil (); v.type = %s_TYPE_INTEGER; v.u.integer = i; return v; }
static inline %s_value %s_float (double d)
{ %s_value v = %s_nil (); v.type = %s_TYPE_FLOAT; v.u.real = d; return v; }
/* The bytes are borrowed: they must outlive the call. */
static inline %s_value %s_string_n (const char *s, size_t n)
{ %s_value v = %s_nil (); v.type = %s_TYPE_STRING; v.data = (void *) s; v.size = n; return v; }
static inline %s_value %s_string (const char *s)
{ return %s_string_n (s, strlen (s)); }
static inline %s_value %s_bytes (const void *p, size_t n)
{ %s_value v = %s_nil (); v.type = %s_TYPE_BYTES; v.data = (void *) p; v.size = n; return v; }
static inline %s_value %s_vector (%s_value *items, size_t n)
{ %s_value v = %s_nil (); v.type = %s_TYPE_VECTOR; v.data = items; v.size = n; return v; }
static inline %s_value %s_function (%s_callback f, void *user)
{ %s_value v = %s_nil (); v.type = %s_TYPE_CALLBACK;
  v.u.integer = (int64_t) (intptr_t) f; v.data = user; return v; }
"
             prefix prefix prefix prefix prefix
             prefix prefix prefix
             prefix prefix prefix prefix prefix prefix prefix prefix
             prefix prefix prefix prefix prefix
             prefix prefix prefix
             prefix prefix prefix prefix u
             prefix prefix prefix prefix u
             prefix prefix prefix prefix u
             prefix prefix prefix
             prefix prefix prefix prefix u
             prefix prefix prefix prefix prefix u
             prefix prefix prefix prefix prefix u)
     "\n#ifdef __cplusplus\n}\n#endif\n#endif\n")))

(defun nelisp-embed--pc (name version)
  (concat "prefix=${pcfiledir}/../..\nlibdir=${prefix}/lib\nincludedir=${prefix}/include\n\n"
          (format "Name: %s\nDescription: %s with the NeLisp runtime\nVersion: %s\n" name name version)
          (format "Libs: -L${libdir} -l%s\nLibs.private: -lpthread -ldl\nCflags: -I${includedir}\n" name)))

(defconst nelisp-embed--source-directory
  (file-name-directory (or load-file-name buffer-file-name default-directory)))

(defun nelisp-embed--unit (prefix digest payload exports)
  "Compile the loader and add PAYLOAD as its read-only data."
  (let* ((forms (nelisp-embed--loader-forms prefix digest))
         (unit (nelisp-library--compile forms exports 'elf)))
    (unless (member (plist-get unit :rodata) '(nil ""))
      (error "The loader may not have read-only data of its own"))
    (plist-put unit :rodata payload)
    (setf (plist-get unit :symbols)
          (cons (list :name "nle_payload" :value 0 :size (length payload)
                      :section 'rodata :bind 'local :type 'object)
                (cl-remove "nle_payload" (plist-get unit :symbols)
                           :key (lambda (s) (plist-get s :name)) :test #'equal)))
    (plist-put unit :extern-symbols
               (delete "nle_payload" (plist-get unit :extern-symbols)))))

;;;###autoload
(defun nelisp-embed-make (specification output &optional runtime image)
  "Write under OUTPUT the library that SPECIFICATION describes.
SPECIFICATION is a file with the property list (:name :version :prefix
:lisp).  RUNTIME is the runtime built with NELISP_STANDALONE_LIBRARY=1,
default target/nelisp-lib beside the sources, and IMAGE a heap image that
was baked with exactly that runtime."
  (let* ((spec-file (expand-file-name specification))
         (directory (file-name-directory spec-file))
         (spec (car (read-from-string
                     (decode-coding-string (nelisp-embed--file spec-file) 'utf-8))))
         (name (plist-get spec :name))
         (version (or (plist-get spec :version) "0.0.0"))
         (prefix (or (plist-get spec :prefix)
                     (replace-regexp-in-string "[^A-Za-z0-9]" "_" (or name ""))))
         (root (expand-file-name ".." nelisp-embed--source-directory))
         (runtime (expand-file-name (or runtime (expand-file-name "target/nelisp-lib" root))))
         (image (expand-file-name (or image (concat runtime ".image"))))
         (major (car (split-string version "\\."))))
    (unless (and (stringp name) (string-match-p "\\`[A-Za-z_][A-Za-z0-9_.-]*\\'" name))
      (error "Invalid library :name: %S" name))
    (let* ((application
            (mapconcat (lambda (file)
                         (concat (decode-coding-string
                                  (nelisp-embed--file (expand-file-name file directory))
                                  'utf-8)
                                 "\n"))
                       (plist-get spec :lisp) ""))
           (serve (decode-coding-string
                   (nelisp-embed--file (expand-file-name "nelisp-embed-serve.el"
                                                         nelisp-embed--source-directory))
                   'utf-8))
           (made (nelisp-embed--payload (nelisp-embed--file runtime)
                                        (nelisp-embed--file image) serve application))
           (exports (nelisp-embed--exports prefix))
           (unit (nelisp-embed--unit prefix (cdr made) (car made) exports))
           (lib (expand-file-name "lib" output))
           (soname (format "lib%s.so.%s" name major))
           (real (format "lib%s.so.%s" name version))
           (plan (list :forms nil :exports exports :name name :version version
                       :source-directory directory)))
      (make-directory (expand-file-name "pkgconfig" lib) t)
      (make-directory (expand-file-name "include" output) t)
      (nelisp-library-write-bytes
       (expand-file-name real lib)
       (nelisp-library-elf-shared-bytes plan unit
                                        (nelisp-library--imports nelisp-embed--imports t)
                                        soname)
       #o755)
      (dolist (link (list soname (format "lib%s.so" name)))
        (let ((path (expand-file-name link lib)))
          (when (file-symlink-p path) (delete-file path))
          (make-symbolic-link real path t)))
      (nelisp-library-write-bytes (expand-file-name (format "lib%s.a" name) lib)
                                  (nelisp-library-elf-archive-bytes name unit) #o644)
      (nelisp-library-write-bytes
       (expand-file-name (format "include/%s.h" name) output)
       (encode-coding-string (nelisp-embed--header name prefix version) 'utf-8) #o644)
      (nelisp-library-write-bytes
       (expand-file-name (format "pkgconfig/%s.pc" name) lib)
       (encode-coding-string (nelisp-embed--pc name version) 'utf-8) #o644)
      output)))

(provide 'nelisp-embed)
;;; nelisp-embed.el ends here
