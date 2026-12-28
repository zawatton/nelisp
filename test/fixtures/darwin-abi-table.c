/* Print the constants, sizes and offsets of the system headers.

   Nothing runs: the values are written into the assembler output.
     clang -target arm64-apple-macos12 -S -o - darwin-abi-table.c | \
       sed -n 's/^.*@ABI //p'
   With Apple's headers that gives darwin-abi-table.txt.  On Linux x86-64 the
   same file gives the other column of nelisp-darwin-abi-table.  */
#ifndef __APPLE__
# define _GNU_SOURCE 1
#endif
#include <stddef.h>
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <netinet/in.h>
#include <netinet/tcp.h>
#include <poll.h>
#include <pthread.h>
#include <signal.h>
#include <stdio.h>
#include <sys/ioctl.h>
#include <sys/mman.h>
#include <sys/resource.h>
#include <sys/select.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/time.h>
#include <sys/un.h>
#include <sys/utsname.h>
#include <sys/wait.h>
#include <termios.h>
#include <time.h>
#include <limits.h>
#include <sys/file.h>
#ifndef __APPLE__
# ifndef RENAME_NOREPLACE
#  include <linux/fs.h>
# endif
#endif

/* glibc 2.42 made speed_t the baud rate itself, so B38400 reads 38400
   there; nelisp hands the kernel's termios word (015) to ioctl.  */
#if !defined(__APPLE__) && B38400 == 38400
#undef B38400
#define B38400 0000017
#endif
#if !defined(__APPLE__) && B9600 == 9600
#undef B9600
#define B9600 0000015
#endif
#if !defined(__APPLE__) && B19200 == 19200
#undef B19200
#define B19200 0000016
#endif

#define V(name, value) \
  __asm__ volatile ("\n#@ABI " name " %c0" :: "i" ((long) (value)));
#define C(name) V (#name, name)
#define O(type, member) V (#type "." #member, offsetof (struct type, member))
#define S(type) V (#type ".sizeof", sizeof (struct type))

void
table (void)
{
  C (O_WRONLY) C (O_RDWR) C (O_NONBLOCK) C (O_APPEND) C (O_CREAT) C (O_TRUNC)
  C (O_EXCL) C (O_NOFOLLOW) C (O_NOCTTY) C (O_DIRECTORY) C (O_CLOEXEC)
  C (F_DUPFD) C (F_GETFD) C (F_SETFD) C (F_GETFL) C (F_SETFL) C (F_GETLK)
  C (F_SETLK) C (F_SETLKW) C (F_DUPFD_CLOEXEC) C (FD_CLOEXEC) C (F_RDLCK)
  C (F_WRLCK) C (F_UNLCK)
  O (flock, l_type) O (flock, l_whence) O (flock, l_start) O (flock, l_len)
  O (flock, l_pid) S (flock)
  C (AT_FDCWD) C (AT_EACCESS) C (AT_SYMLINK_NOFOLLOW) C (AT_SYMLINK_FOLLOW)
  C (AT_REMOVEDIR) C (UTIME_NOW) C (UTIME_OMIT)
  C (PROT_READ) C (PROT_WRITE) C (PROT_EXEC) C (MAP_SHARED) C (MAP_PRIVATE)
  C (MAP_FIXED) C (MAP_NORESERVE) C (MAP_ANON)
  S (stat) O (stat, st_dev) O (stat, st_mode) O (stat, st_nlink)
  O (stat, st_ino) O (stat, st_uid) O (stat, st_gid) O (stat, st_rdev)
  O (stat, st_size) O (stat, st_blocks) O (stat, st_blksize)
#ifdef __APPLE__
  V ("stat.st_atime", offsetof (struct stat, st_atimespec))
  V ("stat.st_mtime", offsetof (struct stat, st_mtimespec))
  V ("stat.st_ctime", offsetof (struct stat, st_ctimespec))
  O (dirent, d_namlen)
#else
  V ("stat.st_atime", offsetof (struct stat, st_atim))
  V ("stat.st_mtime", offsetof (struct stat, st_mtim))
  V ("stat.st_ctime", offsetof (struct stat, st_ctim))
#endif
  O (dirent, d_ino) O (dirent, d_reclen) O (dirent, d_type) O (dirent, d_name)
  C (CLOCK_REALTIME) C (CLOCK_MONOTONIC) C (CLOCK_PROCESS_CPUTIME_ID)
  C (CLOCK_THREAD_CPUTIME_ID) C (CLOCK_MONOTONIC_RAW)
  S (timespec) S (timeval) O (timeval, tv_usec)
  V ("timeval.tv_usec.size", sizeof ((struct timeval *) 0)->tv_usec)
  C (SIGCHLD) C (SIGUSR1) C (SIGUSR2) C (SIGPIPE)
  C (SIG_BLOCK) C (SIG_UNBLOCK) C (SIG_SETMASK)
  C (SA_NOCLDSTOP) C (SA_NOCLDWAIT) C (SA_SIGINFO) C (SA_ONSTACK)
  C (SA_RESTART) C (SA_NODEFER)
  V ("SA_RESETHAND", SA_RESETHAND & 0xffffffffL)
  C (WNOHANG) C (WUNTRACED) C (WCONTINUED)
  S (rusage) O (rusage, ru_utime) O (rusage, ru_stime) O (rusage, ru_maxrss)
  C (RLIMIT_STACK) C (RLIMIT_CORE) C (RLIMIT_AS) C (RLIMIT_MEMLOCK)
  C (RLIMIT_NPROC) C (RLIMIT_NOFILE) S (utsname)
  C (TIOCGWINSZ) C (TIOCSWINSZ) C (TIOCSCTTY) C (TIOCNOTTY) C (TIOCGPGRP)
  C (TIOCSPGRP) C (FIONREAD) C (FIONBIO)
  C (IXON) C (IXOFF) C (IXANY) C (IMAXBEL) C (IUTF8) C (ICRNL)
  C (OPOST) C (ONLCR) C (OCRNL) C (ONOCR) C (ONLRET)
  C (CSIZE) C (CS8) C (CSTOPB) C (CREAD) C (PARENB) C (PARODD) C (HUPCL)
  C (CLOCAL)
  C (ISIG) C (ICANON) C (ECHO) C (ECHOE) C (ECHOK) C (ECHONL) C (NOFLSH)
  C (TOSTOP) C (ECHOCTL) C (ECHOPRT) C (ECHOKE) C (FLUSHO) C (PENDIN)
  C (IEXTEN)
  C (VINTR) C (VQUIT) C (VERASE) C (VKILL) C (VEOF) C (VTIME) C (VMIN)
  C (VSTART) C (VSTOP) C (VSUSP) C (VEOL) C (VREPRINT) C (VDISCARD)
  C (VWERASE) C (VLNEXT) C (VEOL2)
  S (pollfd) O (pollfd, events) O (pollfd, revents)
  C (POLLIN) C (POLLPRI) C (POLLOUT) C (POLLERR) C (POLLHUP) C (POLLNVAL)
  V ("fd_set.sizeof", sizeof (fd_set))
  C (AF_UNIX) C (AF_INET) C (AF_INET6) C (SOCK_STREAM) C (SOCK_DGRAM)
  C (SOL_SOCKET) C (SO_REUSEADDR) C (SO_TYPE) C (SO_ERROR) C (SO_BROADCAST)
  C (SO_SNDBUF) C (SO_RCVBUF) C (SO_KEEPALIVE) C (SO_REUSEPORT)
  C (SO_RCVTIMEO) C (SO_SNDTIMEO) C (IPPROTO_TCP) C (TCSANOW) C (TCIFLUSH) C (B38400)
  C (SHUT_RDWR) C (LOCK_EX) C (LOCK_NB) C (LOCK_UN) C (RUSAGE_CHILDREN)
  C (ITIMER_REAL) C (IGNCR) C (INLCR) C (ISTRIP) C (BRKINT)
  C (IPPROTO_IPV6) C (IPV6_V6ONLY) C (TCP_NODELAY)
  C (MSG_OOB) C (MSG_PEEK) C (MSG_WAITALL) C (MSG_DONTWAIT)
  O (sockaddr, sa_family)
  V ("sockaddr.sa_family.size", sizeof ((struct sockaddr *) 0)->sa_family)
  S (sockaddr_in) O (sockaddr_in, sin_port) O (sockaddr_in, sin_addr)
  S (sockaddr_in6) O (sockaddr_in6, sin6_addr) O (sockaddr_in6, sin6_scope_id)
  S (sockaddr_un) O (sockaddr_un, sun_path)
#ifdef __APPLE__
  C (MAP_JIT) C (OXTABS) C (SO_LINGER_SEC) C (PTHREAD_STACK_MIN)
  S (sigaction) O (sigaction, sa_mask) O (sigaction, sa_flags)
  V ("sigaction.sa_handler", offsetof (struct sigaction, __sigaction_u))
  V ("sigset_t.sizeof", sizeof (sigset_t))
  S (termios) O (termios, c_iflag) O (termios, c_oflag) O (termios, c_cflag)
  O (termios, c_lflag) O (termios, c_cc)
  V ("pthread_attr_t.sizeof", sizeof (pthread_attr_t))
  C (PTHREAD_CREATE_DETACHED) C (RENAME_EXCL) C (RENAME_SWAP)
#else
  C (TIOCSPTLCK) C (TIOCGPTN) C (TCGETS) C (TCSETS) C (TCSETSW) C (TCSETSF)
  C (TCFLSH) C (TCSBRK) C (MAP_FIXED_NOREPLACE) C (RENAME_NOREPLACE)
  C (RENAME_EXCHANGE) V ("OXTABS", XTABS) V ("SO_LINGER_SEC", SO_LINGER)
  C (B9600) C (B19200) C (AT_EMPTY_PATH) C (CBAUD) C (TIMER_ABSTIME)
  C (SOCK_NONBLOCK) C (SOCK_CLOEXEC) C (TIOCGSID)
#endif
  /* Error numbers.  */
  C (EDEADLK) C (EAGAIN) C (EINPROGRESS) C (EALREADY) C (ENOTSOCK)
  C (EDESTADDRREQ) C (EMSGSIZE) C (EPROTOTYPE) C (ENOPROTOOPT)
  C (EPROTONOSUPPORT) C (ESOCKTNOSUPPORT) C (ENOTSUP) C (EPFNOSUPPORT)
  C (EAFNOSUPPORT) C (EADDRINUSE) C (EADDRNOTAVAIL) C (ENETDOWN)
  C (ENETUNREACH) C (ENETRESET) C (ECONNABORTED) C (ECONNRESET) C (ENOBUFS)
  C (EISCONN) C (ENOTCONN) C (ESHUTDOWN) C (ETOOMANYREFS) C (ETIMEDOUT)
  C (ECONNREFUSED) C (ELOOP) C (ENAMETOOLONG) C (EHOSTDOWN) C (EHOSTUNREACH)
  C (ENOTEMPTY) C (EUSERS) C (EDQUOT) C (ESTALE) C (EREMOTE) C (ENOLCK)
  C (ENOSYS) C (EOVERFLOW) C (ECANCELED) C (EIDRM) C (ENOMSG) C (EILSEQ)
  C (EBADMSG) C (EMULTIHOP) C (ENODATA) C (ENOLINK) C (ENOSR) C (ENOSTR)
  C (EPROTO) C (ETIME) C (EOPNOTSUPP) C (ENOTRECOVERABLE) C (EOWNERDEAD)
}
