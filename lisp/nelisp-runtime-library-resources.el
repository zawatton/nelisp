;;; nelisp-runtime-library-resources.el --- Release what Lisp opened -*- lexical-binding: t; -*-

;;; Commentary:

;; The Linux library records every descriptor and child process which the
;; runtime creates and releases them when the runtime is destroyed or a create
;; fails.  Nothing else of the host is touched: a descriptor is closed only
;; while it still names the file, pipe or socket which was recorded, and only
;; children which the runtime started are signalled or reaped.
;;
;; The creating functions of the captured reader are wrapped, not rebuilt.  The
;; library link copies the position-independent prologue of each one into a
;; trampoline `nl_library_orig_NAME', which continues in the original body, and
;; replaces the start of NAME with a jump to `nl_library_replace_NAME'.  Timers
;; are Lisp objects in the arena and go with it.

;;; Code:

(require 'cl-lib)

(defconst nelisp-library-runtime-resources-wrapped
  '("nl_os_interpreted_syscall" "nl_os_net_call" "nl_os_process_pipe"
    "nl_os_process_fork" "nl_os_process_wait4" "nl_os_close_handle"
    "nl_os_open_read" "nl_os_open_write_truncate" "nl_os_open_write_append"
    "nl_os_open_dir" "nl_socket_listen_impl_w" "nl_socket_accept_impl_w"
    "nl_socket_connect_impl_w")
  "Reader functions which the library calls through a trampoline.")

(defconst nelisp-library-runtime-resources-replaced
  (append nelisp-library-runtime-resources-wrapped
          '("nl_bi_portable_process_syscall" "bf_fork_spawn_w"))
  "Reader functions which the library redirects for resource tracking.")

(defconst nelisp-library-runtime-resources--foreign
  '("posix_spawn" "posix_spawnp" "waitpid" "wait4" "close" "open" "socket" "pipe"
    "pipe2" "dup" "accept" "accept4" "posix_openpt" "epoll_create1" "socketpair" "fork")
  "C functions which Lisp can reach with `dlsym' and which the library records.
The order gives the slots of the table of real addresses.")

(defun nelisp-library-runtime-resources-rename-imports (units)
  "Redirect the `dlsym' references of copied UNITS to the library."
  (dolist (unit units units)
    (plist-put unit :relocs
               (mapcar (lambda (reloc)
                         (if (equal (plist-get reloc :symbol) "dlsym")
                             (plist-put (copy-sequence reloc) :symbol "nl_library_dlsym")
                           reloc))
                       (plist-get unit :relocs)))))

(defun nelisp-library-runtime-resources--foreign-forms ()
  "Return the forms behind `dlsym': wrappers with the C calling convention."
  (let* ((names nelisp-library-runtime-resources--foreign)
         (slot (lambda (text) (* 8 (cl-position text names :test #'equal))))
         (wrapper (lambda (text) (intern (concat "nl_library_ffi_" text))))
         (label (lambda (i) (intern (format "nl_library_ffi_name_%d" i))))
         (real (lambda (text)
                 `(heap-read-u64 (data-addr nl_library_ffi_real) ,(funcall slot text))))
         (note (lambda (text args)
                 `(defun ,(funcall wrapper text) ,args
                    (nl_library_fd_note
                     (nl_library_int32 (call-ptr ,(funcall real text) ,@args))))))
         (spawn (lambda (text)
                  `(defun ,(funcall wrapper text) (pidp path actions attributes argv envp)
                     (let ((rc (nl_library_int32
                                (call-ptr ,(funcall real text) pidp path actions attributes
                                          argv envp))))
                       (seq (if (and (= rc 0) (/= pidp 0))
                                (nl_library_pid_note (heap-read-u32 pidp 0))
                              0)
                            rc)))))
         (collect (lambda (text args)
                    `(defun ,(funcall wrapper text) ,args
                       (let ((n (nl_library_int32 pid)))
                         (if (or (<= n 0) (= (nl_library_pid_slot n) 0)) -1
                           (let ((r (nl_library_int32
                                     (call-ptr ,(funcall real text) n ,@(cdr args)))))
                             (seq (nl_library_pid_forget r) r))))))))
    `((data-blob nl_library_ffi_real ,(make-list (* 8 (length names)) 0) bss)
      (data-blob nl_library_ffi_table ,(make-list (* 8 (length names)) 0) data
                 ,(cl-loop for text in names for i from 0
                           collect (list (* i 8) (funcall wrapper text) 0)))
      ,@(cl-loop for text in names for i from 0
                 collect `(data-blob ,(funcall label i)
                                     ,(append (string-to-list text) (list 0)) rodata))
      (defun nl_library_int32 (value)
        (let ((v (logand value 4294967295)))
          (if (>= v 2147483648) (- v 4294967296) v)))
      ,(funcall spawn "posix_spawn")
      ,(funcall spawn "posix_spawnp")
      ;; Only the runtime's own children may be collected.
      ,(funcall collect "waitpid" '(pid statusp options))
      ,(funcall collect "wait4" '(pid statusp options usage))
      (defun nl_library_ffi_close (fd)
        (seq (nl_library_fd_forget (nl_library_int32 fd))
             (nl_library_int32 (call-ptr ,(funcall real "close") fd))))
      ,(funcall note "open" '(path flags mode))
      ,(funcall note "socket" '(family type protocol))
      ,(funcall note "dup" '(fd))
      ,(funcall note "accept" '(fd address length))
      ,(funcall note "accept4" '(fd address length flags))
      ,(funcall note "posix_openpt" '(flags))
      ,(funcall note "epoll_create1" '(flags))
      (defun nl_library_ffi_pipe (pair)
        (nl_library_pair_note (nl_library_int32 (call-ptr ,(funcall real "pipe") pair)) pair))
      (defun nl_library_ffi_pipe2 (pair flags)
        (nl_library_pair_note (nl_library_int32 (call-ptr ,(funcall real "pipe2") pair flags))
                              pair))
      (defun nl_library_ffi_socketpair (family type protocol pair)
        (nl_library_pair_note
         (nl_library_int32 (call-ptr ,(funcall real "socketpair") family type protocol pair))
         pair))
      (defun nl_library_ffi_fork ()
        (nl_library_pid_note (nl_library_int32 (call-ptr ,(funcall real "fork")))))
      (defun nl_library_dlsym (handle name)
        (let ((p (extern-call dlsym handle name)))
          (if (or (= p 0) (= name 0)) p
            (cond
             ,@(cl-loop for i from 0 below (length names)
                        collect `((= (extern-call strcmp name (data-addr ,(funcall label i))) 0)
                                  (seq (ptr-write-u64 (data-addr nl_library_ffi_real) ,(* 8 i) p)
                                       (heap-read-u64 (data-addr nl_library_ffi_table) ,(* 8 i)))))
             (t p))))))))

(defun nelisp-library-runtime-resources--prologue (text offset)
  "Return the length of the movable prologue of the function at OFFSET in TEXT.
The prologue is push rbp; mov rbp,rsp; register pushes; sub rsp,imm32."
  (let ((i offset))
    (unless (equal (substring text i (+ i 4)) (unibyte-string #x55 #x48 #x89 #xe5))
      (error "Unexpected prologue"))
    (setq i (+ i 4))
    (while (or (<= #x50 (aref text i) #x57)
               (and (= (aref text i) #x41) (<= #x50 (aref text (1+ i)) #x57)))
      (setq i (+ i (if (= (aref text i) #x41) 2 1))))
    (unless (equal (substring text i (+ i 3)) (unibyte-string #x48 #x81 #xec))
      (error "Unexpected prologue"))
    (- (+ i 7) offset)))

(defun nelisp-library-runtime-resources-wrap-units (units)
  "Return copies of UNITS with continuation symbols, followed by trampolines.
Call this before the starts of the functions are replaced."
  (let ((units (copy-tree units))
        (pending (copy-sequence nelisp-library-runtime-resources-wrapped))
        trampolines)
    (dolist (unit units)
      (let (added)
        (dolist (symbol (plist-get unit :symbols))
          (let ((name (plist-get symbol :name)))
            (when (member name pending)
              (setq pending (delete name pending))
              (let* ((offset (plist-get symbol :value))
                     (text (cdr (assq 'text (plist-get unit :sections))))
                     (length (nelisp-library-runtime-resources--prologue text offset))
                     (cont (concat "nl_library_cont_" name)))
                (dolist (reloc (plist-get unit :relocs))
                  (when (and (memq (plist-get reloc :section) '(nil text))
                             (> (+ (plist-get reloc :offset) 4) offset)
                             (< (plist-get reloc :offset) (+ offset length)))
                    (error "Relocation in the prologue of %s" name)))
                (push (list :name cont :value (+ offset length) :size 0
                            :section 'text :bind 'global :type 'func)
                      added)
                (push (list :name (concat "nl_library_orig_" name ".o")
                            :sections (list (cons 'text (concat (substring text offset (+ offset length))
                                                               (unibyte-string #xe9 0 0 0 0))))
                            :symbols (list (list :name (concat "nl_library_orig_" name)
                                                 :value 0 :size (+ length 5) :section 'text
                                                 :bind 'global :type 'func))
                            :relocs (list (list :offset (1+ length) :type 'pc32 :symbol cont
                                                :addend 0 :section 'text)))
                      trampolines)))))
        (when added
          (plist-put unit :symbols (append (plist-get unit :symbols) added)))))
    (when pending (error "Missing wrapped functions %S" pending))
    (append units (nreverse trampolines))))

(defun nelisp-library-runtime-resources-forms ()
  "Return the Linux forms which track and release the runtime's resources."
  (let ((owner '(= (syscall-direct 39 0 0 0 0 0 0)
                   (heap-read-u64 (data-addr nl_library_owner) 0))))
    `(,@(nelisp-library-runtime-resources--foreign-forms)
      (data-blob nl_library_fds ,(make-list (* 4096 24) 0) bss)
      (data-blob nl_library_pids ,(make-list 2048 0) bss)
      (data-blob nl_library_statbuf ,(make-list 144 0) bss)
      ;; Descriptors: one slot per number, with the device and inode.
      (defun nl_library_fd_slot (fd) (+ (data-addr nl_library_fds) (* fd 24)))
      (defun nl_library_fd_note (fd)
        (if (< fd 0) fd
          (if (>= fd 4096) (seq (syscall-direct 3 fd 0 0 0 0 0) -24)
            (let ((st (data-addr nl_library_statbuf)) (slot (nl_library_fd_slot fd)))
              (seq (if (= (syscall-direct 5 fd st 0 0 0 0) 0)
                       (seq (ptr-write-u64 slot 0 1)
                            (ptr-write-u64 slot 8 (heap-read-u64 st 0))
                            (ptr-write-u64 slot 16 (heap-read-u64 st 8)))
                     0)
                   fd)))))
      (defun nl_library_fd_forget (fd)
        (if (and (>= fd 0) (< fd 4096)) (ptr-write-u64 (nl_library_fd_slot fd) 0 0) 0))
      (defun nl_library_fd_owned (fd)
        (if (and (>= fd 0) (< fd 4096)) (heap-read-u64 (nl_library_fd_slot fd) 0) 0))
      (defun nl_library_pair_note (rc pair)
        (seq (if (< rc 0) 0
               (seq (nl_library_fd_note (heap-read-u32 pair 0))
                    (nl_library_fd_note (heap-read-u32 pair 4))))
             rc))
      ;; Children.
      (defun nl_library_pid_slot (pid)
        (let ((i 0) (found 0) (table (data-addr nl_library_pids)))
          (seq (while (and (= found 0) (< i 256))
                 (seq (if (= (heap-read-u64 table (* i 8)) pid) (setq found (+ table (* i 8))) 0)
                      (setq i (+ i 1))))
               found)))
      (defun nl_library_pid_note (pid)
        (if (<= pid 0) pid
          (let ((slot (nl_library_pid_slot 0)))
            (if (= slot 0)
                (seq (syscall-direct 62 pid 9 0 0 0 0) (syscall-direct 61 pid 0 0 0 0 0) -11)
              (seq (ptr-write-u64 slot 0 pid) pid)))))
      (defun nl_library_pid_forget (pid)
        (let ((slot (if (> pid 0) (nl_library_pid_slot pid) 0)))
          (if (= slot 0) 0 (ptr-write-u64 slot 0 0))))
      (defun nl_library_release_child (pid)
        ;; WNOHANG first: a child which was already collected, also by the
        ;; host, gets no signal, since its number may be in use again.
        (let ((rc (syscall-direct 61 pid 0 1 0 0 0)))
          (if (/= rc 0) 0
            (seq (syscall-direct 62 (- 0 pid) 9 0 0 0 0)
                 (syscall-direct 62 pid 9 0 0 0 0)
                 (while (= (syscall-direct 61 pid 0 0 0 0 0) -4) 0)
                 0))))
      (defun nl_library_release_os ()
        (let ((i 0) (st (data-addr nl_library_statbuf)))
          (seq
           (while (< i 256)
             (let ((pid (heap-read-u64 (data-addr nl_library_pids) (* i 8))))
               (seq (if (= pid 0) 0 (nl_library_release_child pid))
                    (ptr-write-u64 (data-addr nl_library_pids) (* i 8) 0)
                    (setq i (+ i 1)))))
           (setq i 0)
           (while (< i 4096)
             (let ((slot (nl_library_fd_slot i)))
               (seq (if (and (/= (heap-read-u64 slot 0) 0)
                             (= (syscall-direct 5 i st 0 0 0 0) 0)
                             (= (heap-read-u64 st 0) (heap-read-u64 slot 8))
                             (= (heap-read-u64 st 8) (heap-read-u64 slot 16)))
                        (syscall-direct 3 i 0 0 0 0 0) 0)
                    (ptr-write-u64 slot 0 0)
                    (setq i (+ i 1)))))
           0)))
      ;; A forked child which leaves Lisp must end, not return into the host.
      (defun nl_library_child_exit (code)
        (if ,owner 0 (syscall-direct 231 code 0 0 0 0 0)))
      (defun nl_library_after_syscall (nr a b d r)
        (if (< r 0) r
          (cond
           ((or (= nr 2) (= nr 257) (= nr 85) (= nr 437) (= nr 41) (= nr 43) (= nr 288)
                (= nr 32) (= nr 213) (= nr 291) (= nr 284) (= nr 290) (= nr 283)
                (= nr 282) (= nr 289) (= nr 253) (= nr 294) (= nr 319) (= nr 434)
                (and (= nr 72) (or (= b 0) (= b 1030))))
            (nl_library_fd_note r))
           ((or (= nr 22) (= nr 293)) (nl_library_pair_note r a))
           ((= nr 53) (nl_library_pair_note r d))
           ;; fork, vfork, clone without CLONE_THREAD.
           ((or (= nr 57) (= nr 58) (and (= nr 56) (= (logand a 65536) 0)))
            (nl_library_pid_note r))
           ((= nr 61) (seq (nl_library_pid_forget r) r))
           (t r))))
      (defun nl_library_replace_nl_os_interpreted_syscall (nr a b c d e f)
        (if (if ,owner 0 1)
            (extern-call nl_library_orig_nl_os_interpreted_syscall nr a b c d e f)
          (cond
           ;; Lisp may not end or replace the host, nor collect its children.
           ((or (= nr 60) (= nr 231)) (seq (extern-call longjmp (data-addr nl_library_jump) 3) 0))
           ((= nr 59) -1)
           ((and (= nr 61) (or (<= a 0) (= (nl_library_pid_slot a) 0))) -10)
           ((= nr 247) -10)
           (t
            (let ((keep (if (and (or (= nr 33) (= nr 292))
                                 (= (nl_library_fd_owned b) 0)
                                 (>= (syscall-direct 72 b 1 0 0 0 0) 0))
                            1 0))
                  (i a))
              (seq
               (if (= nr 3) (nl_library_fd_forget a) 0)
               (if (= nr 436)
                   (while (and (<= i b) (< i 4096))
                     (seq (nl_library_fd_forget i) (setq i (+ i 1))))
                 0)
               (let ((r (extern-call nl_library_orig_nl_os_interpreted_syscall nr a b c d e f)))
                 (if (or (= nr 33) (= nr 292))
                     (if (= keep 1) r (nl_library_fd_note r))
                   (nl_library_after_syscall nr a b d r)))))))))
      (defun nl_library_replace_nl_bi_portable_process_syscall (args)
        (let ((nr (extern-call nl_bi_portable_syscall_nr (extern-call wf_arg_ptr args 0))))
          (if (< nr 0) -1
            (nl_library_replace_nl_os_interpreted_syscall
             nr
             (extern-call nl_bi_argval_or_zero args 1) (extern-call nl_bi_argval_or_zero args 2)
             (extern-call nl_bi_argval_or_zero args 3) (extern-call nl_bi_argval_or_zero args 4)
             (extern-call nl_bi_argval_or_zero args 5) (extern-call nl_bi_argval_or_zero args 6)))))
      (defun nl_library_replace_nl_os_net_call (op a b c d e)
        (seq (if (= op 5) (nl_library_fd_forget a) 0)
             (let ((r (extern-call nl_library_orig_nl_os_net_call op a b c d e)))
               (if (or (= op 0) (= op 4)) (nl_library_fd_note r) r))))
      (defun nl_library_replace_nl_os_process_pipe (pipev)
        (nl_library_pair_note (extern-call nl_library_orig_nl_os_process_pipe pipev) pipev))
      (defun nl_library_replace_nl_os_process_fork ()
        (nl_library_pid_note (extern-call nl_library_orig_nl_os_process_fork)))
      (defun nl_library_replace_nl_os_process_wait4 (pid statusp options)
        (if (and ,owner (or (<= pid 0) (= (nl_library_pid_slot pid) 0))) -10
          (let ((r (extern-call nl_library_orig_nl_os_process_wait4 pid statusp options)))
            (seq (nl_library_pid_forget r) r))))
      (defun nl_library_replace_nl_os_close_handle (fd)
        (seq (nl_library_fd_forget fd) (extern-call nl_library_orig_nl_os_close_handle fd)))
      (defun nl_library_replace_nl_os_open_read (path)
        (nl_library_fd_note (extern-call nl_library_orig_nl_os_open_read path)))
      (defun nl_library_replace_nl_os_open_write_truncate (path)
        (nl_library_fd_note (extern-call nl_library_orig_nl_os_open_write_truncate path)))
      (defun nl_library_replace_nl_os_open_write_append (path)
        (nl_library_fd_note (extern-call nl_library_orig_nl_os_open_write_append path)))
      (defun nl_library_replace_nl_os_open_dir (path)
        (nl_library_fd_note (extern-call nl_library_orig_nl_os_open_dir path)))
      ;; The socket primitives answer a Lisp word; a fixnum is the descriptor.
      (defun nl_library_socket_result (word)
        (seq (if (or (= word 0) (= word 3)) 0
               (if (= (extern-call nl_val_tag word) 2)
                   (nl_library_fd_note (extern-call nl_word_payload word))
                 0))
             word))
      (defun nl_library_replace_nl_socket_listen_impl_w (args pad)
        (nl_library_socket_result (extern-call nl_library_orig_nl_socket_listen_impl_w args pad)))
      (defun nl_library_replace_nl_socket_accept_impl_w (args pad)
        (nl_library_socket_result (extern-call nl_library_orig_nl_socket_accept_impl_w args pad)))
      (defun nl_library_replace_nl_socket_connect_impl_w (args pad)
        (nl_library_socket_result (extern-call nl_library_orig_nl_socket_connect_impl_w args pad)))
      (defun nl_library_replace_bf_fork_spawn_w (args env pad)
        (let ((pid (nl_library_replace_nl_os_interpreted_syscall 57 0 0 0 0 0 0)))
          (seq
           (if (= pid 0)
               (let ((out (extern-call nl_alloc_bytes_uncheck 32 8)))
                 (seq (extern-call nelisp_eval_call (extern-call wf_arg_ptr args 0) env out)
                      (syscall-direct 231 0 0 0 0 0 0)))
             0)
           (extern-call nl_imm_int 1)))))))

(defconst nelisp-library-runtime-resources-windows-imports
  '(("CreateFileW" . "nl_library_CreateFileW")
    ("CreatePipe" . "nl_library_CreatePipe")
    ("CreateProcessW" . "nl_library_CreateProcessW")
    ("DuplicateHandle" . "nl_library_DuplicateHandle")
    ("FindFirstFileW" . "nl_library_FindFirstFileW")
    ("FindClose" . "nl_library_FindClose")
    ("CloseHandle" . "nl_library_CloseHandle")
    ("socket" . "nl_library_socket")
    ("accept" . "nl_library_accept")
    ("closesocket" . "nl_library_closesocket"))
  "Imports of the captured reader which the Win64 library records.")

(defun nelisp-library-runtime-resources-windows-forms ()
  "Return the Win64 forms which track and release the runtime's handles.
A slot holds a handle and its kind: 1 kernel object, 2 socket, 3 directory
search, 4 the library's own reference to a child process."
  `((data-blob nl_library_handles_os ,(make-list (* 4096 16) 0) bss)
    (data-blob nl_library_dup ,(make-list 8 0) bss)
    (defun nl_library_os_find (handle)
      (let ((i 0) (found 0) (table (data-addr nl_library_handles_os)))
        (seq (while (and (= found 0) (< i 4096))
               (seq (if (= (heap-read-u64 table (* i 16)) handle)
                        (if (= (heap-read-u64 table (+ (* i 16) 8)) 4) 0
                          (setq found (+ table (* i 16))))
                      0)
                    (setq i (+ i 1))))
             found)))
    (defun nl_library_os_free ()
      (let ((i 0) (found 0) (table (data-addr nl_library_handles_os)))
        (seq (while (and (= found 0) (< i 4096))
               (seq (if (= (heap-read-u64 table (+ (* i 16) 8)) 0) (setq found (+ table (* i 16))) 0)
                    (setq i (+ i 1))))
             found)))
    (defun nl_library_os_note (handle kind)
      (if (or (= handle 0) (= handle -1)) handle
        (let ((slot (nl_library_os_free)))
          (seq (if (= slot 0) 0
                 (seq (ptr-write-u64 slot 0 handle) (ptr-write-u64 slot 8 kind)))
               handle))))
    (defun nl_library_os_forget (handle)
      (let ((slot (nl_library_os_find handle)))
        (if (= slot 0) 0 (seq (ptr-write-u64 slot 0 0) (ptr-write-u64 slot 8 0)))))
    (defun nl_library_os_prune ()
      (let ((i 0) (table (data-addr nl_library_handles_os)))
        (seq (while (< i 4096)
               (seq (if (= (heap-read-u64 table (+ (* i 16) 8)) 4)
                        (if (= (logand (extern-call WaitForSingleObject (heap-read-u64 table (* i 16)) 0)
                                       4294967295)
                               0)
                            (seq (extern-call CloseHandle (heap-read-u64 table (* i 16)))
                                 (ptr-write-u64 table (* i 16) 0)
                                 (ptr-write-u64 table (+ (* i 16) 8) 0))
                          0)
                      0)
                    (setq i (+ i 1))))
             0)))
    (defun nl_library_CreateFileW (name access share security disposition flags template)
      (nl_library_os_note
       (extern-call CreateFileW name access share security disposition flags template) 1))
    (defun nl_library_CreatePipe (reader writer security size)
      (let ((ok (extern-call CreatePipe reader writer security size)))
        (seq (if (= (logand ok 4294967295) 0) 0
               (seq (nl_library_os_note (heap-read-u64 reader 0) 1)
                    (nl_library_os_note (heap-read-u64 writer 0) 1)))
             ok)))
    (defun nl_library_CreateProcessW (application command process thread inherit flags
                                                  environment directory startup information)
      (let ((ok (extern-call CreateProcessW application command process thread inherit flags
                             environment directory startup information)))
        (seq (if (= (logand ok 4294967295) 0) 0
               (seq (nl_library_os_note (heap-read-u64 information 0) 1)
                    (nl_library_os_note (heap-read-u64 information 8) 1)
                    (nl_library_os_prune)
                    (if (= (logand (extern-call DuplicateHandle -1 (heap-read-u64 information 0) -1
                                                (data-addr nl_library_dup) 0 0 2)
                                   4294967295)
                           0)
                        0
                      (nl_library_os_note (heap-read-u64 (data-addr nl_library_dup) 0) 4))))
             ok)))
    (defun nl_library_DuplicateHandle (from source to target access inherit options)
      (let ((ok (extern-call DuplicateHandle from source to target access inherit options)))
        (seq (if (= (logand ok 4294967295) 0) 0
               (seq (if (and (= from -1) (/= (logand options 1) 0)) (nl_library_os_forget source) 0)
                    (if (and (= to -1) (/= target 0)) (nl_library_os_note (heap-read-u64 target 0) 1) 0)))
             ok)))
    (defun nl_library_FindFirstFileW (pattern data)
      (nl_library_os_note (extern-call FindFirstFileW pattern data) 3))
    (defun nl_library_FindClose (handle)
      (seq (nl_library_os_forget handle) (extern-call FindClose handle)))
    (defun nl_library_CloseHandle (handle)
      (seq (nl_library_os_forget handle) (extern-call CloseHandle handle)))
    (defun nl_library_socket (family type protocol)
      (nl_library_os_note (extern-call socket family type protocol) 2))
    (defun nl_library_accept (socket address length)
      (nl_library_os_note (extern-call accept socket address length) 2))
    (defun nl_library_closesocket (socket)
      (seq (nl_library_os_forget socket) (extern-call closesocket socket)))
    (defun nl_library_release_os ()
      (let ((i 0) (table (data-addr nl_library_handles_os)))
        (seq
         ;; Children first, so that nothing still writes to the pipes.
         (while (< i 4096)
           (seq (if (= (heap-read-u64 table (+ (* i 16) 8)) 4)
                    (let ((child (heap-read-u64 table (* i 16))))
                      (seq (if (= (logand (extern-call WaitForSingleObject child 0) 4294967295) 0) 0
                             (seq (extern-call TerminateProcess child 1)
                                  (extern-call WaitForSingleObject child 10000)))
                           (extern-call CloseHandle child)
                           (ptr-write-u64 table (+ (* i 16) 8) 0)))
                  0)
                (setq i (+ i 1))))
         (setq i 0)
         (while (< i 4096)
           (let ((handle (heap-read-u64 table (* i 16)))
                 (kind (heap-read-u64 table (+ (* i 16) 8))))
             (seq (cond ((= kind 1) (extern-call CloseHandle handle))
                        ((= kind 2) (extern-call closesocket handle))
                        ((= kind 3) (extern-call FindClose handle))
                        (t 0))
                  (ptr-write-u64 table (* i 16) 0)
                  (ptr-write-u64 table (+ (* i 16) 8) 0)
                  (setq i (+ i 1)))))
         0)))
    (defun nl_library_child_exit (code) 0)))

(provide 'nelisp-runtime-library-resources)


;;; nelisp-runtime-library-resources.el ends here
