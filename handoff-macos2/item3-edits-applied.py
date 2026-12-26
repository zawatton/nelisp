import re
P='packages/emacs-lib-core/src/'
def ed(p,*prs):
    s=open(p).read()
    for a,b,*n in prs:
        n=n[0] if n else 1
        assert s.count(a)==n,(p,s.count(a),a); s=s.replace(a,b)
    open(p,'w').write(s)
ed('scripts/nelisp-stdlib-prelude.el',
 ("(cond ((= os 1) #x200003c)\n                           ((= os 0) (if (= arch 1) 166 95))","(cond ((= os 1) 95)\n                           ((= os 0) (if (= arch 1) 166 95))",2),
 ("(= errno (if (eq system-type 'darwin) 66 39))","(= errno 39)"),
 ("(= errno (if (eq system-type 'darwin) 63 36))","(= errno 36)"),
 ("(= errno (if (eq system-type 'darwin) 62 40))","(= errno 40)"),
 ("             (darwin (eq system-type 'darwin))\n",""),
 ("(= errno (if darwin 63 36))","(= errno 36)"),("(= errno (if darwin 62 40))","(= errno 40)"),
 ("(= errno (if darwin 70 116))","(= errno 116)"),("(= errno (if darwin 84 75))","(= errno 75)"),
 ("     (cond ((eq system-type 'darwin) #x200002e)\n           ((= (nelisp--target-arch-code) 1) 134)","     (cond ((eq system-type 'darwin) 13)\n           ((= (nelisp--target-arch-code) 1) 134)"),
 ("  (or (and (fboundp 'ptr-call) (fboundp 'require)\n           (ignore-errors","  ;; System calls answer the numbers of Linux on macOS as well, which its C\n  ;; library does not know.\n  (or (and (fboundp 'ptr-call) (fboundp 'require)\n           (not (eq system-type 'darwin))\n           (ignore-errors"),
 ("(if (eq system-type 'darwin) \"libSystem.B.dylib\" \"libc.so.6\")","\"libc.so.6\""),
 ("(and (eq system-type 'gnu/linux) (<= 0 errno 133)","(and (memq system-type '(gnu/linux darwin)) (<= 0 errno 133)"),
 ("               (not (and (eq system-type 'gnu/linux)\n                         (string-prefix-p \"x86_64\" system-configuration))))\n      (error \"copy-file: KEEP","               (not (or (eq system-type 'darwin)\n                        (and (eq system-type 'gnu/linux)\n                             (string-prefix-p \"x86_64\" system-configuration)))))\n      (error \"copy-file: KEEP"),
)
ed('scripts/nelisp-prelude-kernel.el',("(if (eq system-type 'darwin) 0 8)","8"))
ed(P+'emacs-process-posix-signals.el',
 ("(defun emacs-process-posix--syscall (linux darwin a b c)\n  (syscall-direct (if (eq system-type 'darwin) darwin linux) a b c 0 0 0))","(defun emacs-process-posix--syscall (number a b c)\n  (syscall-direct number a b c 0 0 0))"),
 ("62 #x2000025 ","62 "),("61 #x2000007 ","61 "),("121 #x2000097 ","121 "),("16 #x2000036 ","16 "),
 ("           ;; Linux WCONTINUED=8; Darwin WCONTINUED=16.\n           (options (logior 1 2 (if (eq system-type 'darwin) 16 8))))","           ;; WNOHANG, WUNTRACED and WCONTINUED.\n           (options (logior 1 2 8)))"),
 ("(= status (if (eq system-type 'darwin) #x137f #xffff))","(= status #xffff)"))
ed(P+'emacs-process.el',("3 #x2000006 fd","3 fd"),("121 #x2000097 pid","121 pid"),
 ("((and (eq system-type 'gnu/linux)\n                                   (fboundp 'syscall-direct)","((and (memq system-type '(gnu/linux darwin))\n                                   (fboundp 'syscall-direct)"),
 ("                    (and (eq system-type 'gnu/linux)\n                         (string-prefix-p \"x86_64\" system-configuration)\n                         (emacs-process--native-process-p proc)","                    (and (or (eq system-type 'darwin)\n                             (and (eq system-type 'gnu/linux)\n                                  (string-prefix-p \"x86_64\" system-configuration)))\n                         (emacs-process--native-process-p proc)"),
 ("                 (and (eq system-type 'gnu/linux)\n                      (catch 'candidate","                 (and (memq system-type '(gnu/linux darwin))\n                      (catch 'candidate"),
 ("  (when (and (eq system-type 'gnu/linux)\n             (boundp 'system-configuration)\n             (string-prefix-p \"x86_64\" system-configuration)\n             (fboundp 'syscall-direct)\n             (fboundp 'nl-ffi-memory-allocate)","  (when (and (or (eq system-type 'darwin)\n                 (and (eq system-type 'gnu/linux)\n                      (boundp 'system-configuration)\n                      (string-prefix-p \"x86_64\" system-configuration)))\n             (fboundp 'syscall-direct)\n             (fboundp 'nl-ffi-memory-allocate)"))
ed(P+'emacs-process-posix-spawn.el',("(unless (eq system-type 'gnu/linux) (error \"PTY spawn is qualified only on Linux\"))","(unless (memq system-type '(gnu/linux darwin))\n    (error \"PTY spawn is qualified only on Linux and macOS\"))"))
ed(P+'emacs-cc-census-files-w401.el',
 ("     ((= os 0)\n      (cond\n","     ;; macOS takes the numbers of Linux x86-64.\n     ((or (= os 0) (= os 1))\n      (cond\n"),
 ("(if (= arch 1)\n            (syscall-direct 56","(if (and (= os 0) (= arch 1))\n            (syscall-direct 56"),
 ("(if (= arch 1) 64 1)","(if (and (= os 0) (= arch 1)) 64 1)"),("(if (= arch 1) 57 3)","(if (and (= os 0) (= arch 1)) 57 3)"),
 ("     ((= os 1)\n      (syscall-direct (cond ((eq operation 'open) #x2000005)\n                            ((eq operation 'write) #x2000004)\n                            ((eq operation 'close) #x2000006))\n                      a b c 0 0 0))\n",""),
 ("  (let* ((darwin (= (nelisp--target-os-code) 1))\n         (errno (- rc))","  (let* ((errno (- rc))"),
 ("(if darwin 63 36)","36"),("(if darwin 62 40)","40"),("(if darwin 69 122)","122"),("(if darwin 84 75)","75"),("(if darwin 45 95)","95"),
 ("               (bytes (encode-coding-string path coding))\n               (darwin (= (nelisp--target-os-code) 1)))","               (bytes (encode-coding-string path coding)))"),
 ("(if darwin -63 -36)","-36"),("(if darwin #x1000601 #o2001101)","#o2001101"))
ed(P+'emacs-subr-extras.el',
 ("  \"Return the Linux id from syscall number X86-64 or AARCH64, else 1000.\"\n  (if (and (eq system-type 'gnu/linux)","  \"Return the id from syscall number X86-64 or Linux AARCH64, else 1000.\nmacOS takes the numbers of Linux x86-64.\"\n  (if (and (memq system-type '(gnu/linux darwin))"),
 ("(if (string-prefix-p \"aarch64\"\n                                                     system-configuration)","(if (and (eq system-type 'gnu/linux)\n                                         (string-prefix-p \"aarch64\"\n                                                          system-configuration))"))
ed(P+'emacs-cc-byteorder-1.el',("  (and (eq system-type 'gnu/linux)\n       (equal system-configuration \"x86_64-pc-linux-gnu\")))","  (or (eq system-type 'darwin)          ; translated by the runtime\n      (and (eq system-type 'gnu/linux)\n           (equal system-configuration \"x86_64-pc-linux-gnu\"))))"))
ed(P+'comp-run.el',("(when (and (eq system-type 'gnu/linux)\n                     (string-prefix-p \"x86_64\" system-configuration))","(when (or (eq system-type 'darwin)\n                    (and (eq system-type 'gnu/linux)\n                         (string-prefix-p \"x86_64\" system-configuration)))"))
ed('lisp/nelisp-comp-async-worker.el',("(when (and (eq system-type 'gnu/linux)\n             (string-prefix-p \"x86_64\" system-configuration))","(when (or (eq system-type 'darwin)\n            (and (eq system-type 'gnu/linux)\n                 (string-prefix-p \"x86_64\" system-configuration)))"))
ed(P+'files-standalone-buffer.el',("(syscall (and (eq system-type 'gnu/linux)\n                         (fboundp 'syscall-direct)\n                         (cond ((string-prefix-p","(syscall (and (memq system-type '(gnu/linux darwin))\n                         (fboundp 'syscall-direct)\n                         (cond ((eq system-type 'darwin) 280)\n                               ((string-prefix-p"))
ed(P+'emacs-network-syscall-shim.el',
 ("(eq system-type 'gnu/linux)\n             (boundp 'system-configuration)\n             (stringp system-configuration)\n             (string-match-p \"\\\\`\\\\(x86_64\\\\|amd64\\\\)\" system-configuration)","(memq system-type '(gnu/linux darwin))\n             (boundp 'system-configuration)\n             (stringp system-configuration)\n             ;; macOS takes the calls and structures of Linux x86-64.\n             (string-match-p \"\\\\`\\\\(x86_64\\\\|amd64\\\\|.*-darwin\\\\)\"\n                             system-configuration)"),
 ("(eq system-type 'gnu/linux)\n           (boundp 'system-configuration)\n           (stringp system-configuration)\n           (string-match-p \"\\\\`\\\\(x86_64\\\\|amd64\\\\)\" system-configuration)","(memq system-type '(gnu/linux darwin))\n           (boundp 'system-configuration)\n           (stringp system-configuration)\n           (string-match-p \"\\\\`\\\\(x86_64\\\\|amd64\\\\|.*-darwin\\\\)\"\n                           system-configuration)"))
ed('packages/nl-ffi/src/nl-ffi-memory.el',("  (and (boundp 'system-configuration)\n       (stringp system-configuration)\n       (string-match-p \"\\\\`\\\\(x86_64\\\\|amd64\\\\)\" system-configuration)\n       (or (and (eq system-type 'gnu/linux) (fboundp 'syscall-direct))\n           (and (eq system-type 'windows-nt) (fboundp 'nl-ffi-call)))))",
"""  (or (and (boundp 'system-configuration)
           (stringp system-configuration)
           (string-match-p "\\\\`\\\\(x86_64\\\\|amd64\\\\)" system-configuration)
           (or (and (eq system-type 'gnu/linux) (fboundp 'syscall-direct))
               (and (eq system-type 'windows-nt) (fboundp 'nl-ffi-call))))
      ;; The runtime translates the calls of Linux x86-64.
      (and (eq system-type 'darwin) (fboundp 'syscall-direct))))"""))
