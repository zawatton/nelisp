/* Run a macOS arm64 program on AArch64 Linux: a stand-in for the kernel's
   Mach-O loader, for dyld and for the part of libSystem that the runtime uses.

     aarch64-linux-gnu-gcc -O1 -static -pthread -o macho-run macho-run.c -lm
     qemu-aarch64-static macho-run PROGRAM ARGUMENT...

   It is written from Apple's headers, not from the Lisp code that it tests
   (lisp/nelisp-darwin-libsystem.el), and it is strict where macOS is:
   - pages have 16 KiB; mmap, munmap and mprotect refuse other addresses;
   - no memory is writable and executable, apart from MAP_JIT, which is one
     or the other, as pthread_jit_write_protect_np says;
   - the signature must match every page, and code may not contain SVC;
   - open, openat, fcntl and ioctl take the argument after the fixed ones from
     the stack;
   - a function that returns int leaves garbage in the upper half of X0;
   - padding in structures is garbage;
   - poll does not know terminals (POLLNVAL).
   What Linux can not show stays open: real dyld, the hardened kernel, timing.

   Environment: MACHO_RUN_TRACE=1 writes each imported call to standard error;
   MACHO_RUN_COVERAGE=FILE appends the names of the functions called;
   MACHO_RUN_QEMU=PROGRAM runs a Mach-O file that the program executes.  */

#define _GNU_SOURCE 1
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <grp.h>
#include <limits.h>
#include <math.h>
#include <netinet/in.h>
#include <netinet/tcp.h>
#include <poll.h>
#include <pthread.h>
#include <signal.h>
#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/file.h>
#include <sys/ioctl.h>
#include <sys/mman.h>
#include <sys/random.h>
#include <sys/resource.h>
#include <sys/select.h>
#include <sys/socket.h>
#include <sys/sysinfo.h>
#include <time.h>
#include <sys/stat.h>
#include <sys/syscall.h>
#include <sys/time.h>
#include <sys/uio.h>
#include <sys/un.h>
#include <sys/utsname.h>
#include <sys/wait.h>
#include <termios.h>
#include <time.h>
#include <ucontext.h>
#include <unistd.h>

typedef uint8_t u8; typedef uint16_t u16; typedef uint32_t u32;
typedef uint64_t u64; typedef int64_t s64;
#define PAGE 16384ul
#define COUNT(a) (sizeof (a) / sizeof *(a))

static char program[PATH_MAX], *self;
static u64 image_base, image_slide, image_end;

static void __attribute__ ((noreturn, format (printf, 1, 2)))
die (const char *format, ...)
{
  va_list ap;
  va_start (ap, format);
  fputs ("macho-run: ", stderr);
  vfprintf (stderr, format, ap);
  fputc ('\n', stderr);
  _exit (96);
}

/* ---- Results ---- */

static __thread int darwin_errno;

static int
errno_to_darwin (int e)
{
  switch (e)
    {
    case EDEADLK: return 11; case EAGAIN: return 35; case EINPROGRESS: return 36;
    case EALREADY: return 37; case ENOTSOCK: return 38; case EDESTADDRREQ: return 39;
    case EMSGSIZE: return 40; case EPROTOTYPE: return 41; case ENOPROTOOPT: return 42;
    case EPROTONOSUPPORT: return 43; case ESOCKTNOSUPPORT: return 44;
    case EOPNOTSUPP: return 102; case EPFNOSUPPORT: return 46;
    case EAFNOSUPPORT: return 47; case EADDRINUSE: return 48;
    case EADDRNOTAVAIL: return 49; case ENETDOWN: return 50; case ENETUNREACH: return 51;
    case ENETRESET: return 52; case ECONNABORTED: return 53; case ECONNRESET: return 54;
    case ENOBUFS: return 55; case EISCONN: return 56; case ENOTCONN: return 57;
    case ESHUTDOWN: return 58; case ETIMEDOUT: return 60; case ECONNREFUSED: return 61;
    case ELOOP: return 62; case ENAMETOOLONG: return 63; case EHOSTDOWN: return 64;
    case EHOSTUNREACH: return 65; case ENOTEMPTY: return 66; case EUSERS: return 68;
    case EDQUOT: return 69; case ESTALE: return 70; case ENOLCK: return 77;
    case ENOSYS: return 78; case EOVERFLOW: return 84; case ECANCELED: return 89;
    case EILSEQ: return 92; case EPROTO: return 100;
    default: return e <= 34 ? e : 22;
    }
}

/* An int result, with garbage where the ABI leaves the register undefined.  */
static long
ret (long r)
{
  if (r == -1)
    darwin_errno = errno_to_darwin (errno);
  return (long) (0x5a5a5a5a00000000ul | (u32) r);
}
static long ret64 (long r)
{ if (r == -1) darwin_errno = errno_to_darwin (errno); return r; }
static long fail (int e) { darwin_errno = e; return ret64 (-1) , darwin_errno = e, -1; }
static long faili (int e) { fail (e); return (long) 0x5a5a5a5afffffffful; }

static int *x___error (void) { return &darwin_errno; }

/* ---- Files ---- */

static int
open_flags (int f)
{
  int r = f & 3;
  if (f & ~(3 | 4 | 8 | 0x100 | 0x200 | 0x400 | 0x800 | 0x20000 | 0x100000 | 0x1000000))
    die ("open: unknown flags %#x", f);
  if (f & 4) r |= O_NONBLOCK;
  if (f & 8) r |= O_APPEND;
  if (f & 0x100) r |= O_NOFOLLOW;
  if (f & 0x200) r |= O_CREAT;
  if (f & 0x400) r |= O_TRUNC;
  if (f & 0x800) r |= O_EXCL;
  if (f & 0x20000) r |= O_NOCTTY;
  if (f & 0x100000) r |= O_DIRECTORY;
  if (f & 0x1000000) r |= O_CLOEXEC;
  return r;
}

static int
flags_to_darwin (int f)
{
  return (f & 3) | (f & O_NONBLOCK ? 4 : 0) | (f & O_APPEND ? 8 : 0);
}

static int
at (int fd)
{
  if (fd == -100) die ("a Linux AT_FDCWD reached libSystem");
  return fd == -2 ? AT_FDCWD : fd;
}

static int
at_flags (int f)
{
  if (f & ~(0x10 | 0x20 | 0x40 | 0x80)) die ("unknown AT_ flags %#x", f);
  return (f & 0x10 ? AT_EACCESS : 0) | (f & 0x20 ? AT_SYMLINK_NOFOLLOW : 0)
	 | (f & 0x40 ? AT_SYMLINK_FOLLOW : 0) | (f & 0x80 ? AT_REMOVEDIR : 0);
}

/* Terminals are /dev/ttysNNN.  */
static const char *
device (const char *path, char *buf)
{
  if (path && !strncmp (path, "/dev/ttys", 9))
    {
      sprintf (buf, "/dev/pts/%d", atoi (path + 9));
      return buf;
    }
  if (path && !strncmp (path, "/dev/pts/", 9))
    return "/dev/pts/none";
  if (path && !strncmp (path, "/proc", 5) && (path[5] == '/' || !path[5]))
    return "/no-proc-on-macos";
  return path;
}

long
c_openat (int fd, const char *path, int flags, long mode)
{
  char b[64];
  return ret (openat (at (fd), device (path, b), open_flags (flags), (mode_t) mode));
}

struct d_flock { s64 start, len; int pid; short type, whence; };

long
c_fcntl (int fd, int cmd, long arg)
{
  switch (cmd)
    {
    case 0: return ret (fcntl (fd, F_DUPFD, (int) arg));
    case 1: return ret (fcntl (fd, F_GETFD));
    case 2: return ret (fcntl (fd, F_SETFD, (int) arg));
    case 3:
      {
	int r = fcntl (fd, F_GETFL);
	return ret (r < 0 ? r : flags_to_darwin (r));
      }
    case 4: return ret (fcntl (fd, F_SETFL, open_flags ((int) arg)));
    case 67: return ret (fcntl (fd, F_DUPFD_CLOEXEC, (int) arg));
    case 50:			/* F_GETPATH */
      {
	char link[64];
	snprintf (link, sizeof link, "/proc/self/fd/%d", fd);
	ssize_t n = readlink (link, (char *) arg, 1023);
	if (n < 0) return ret (-1);
	((char *) arg)[n] = 0;
	return ret (0);
      }
    case 7: case 8: case 9:
      {
	struct d_flock *d = (void *) arg;
	struct flock l = { .l_whence = d->whence, .l_start = d->start, .l_len = d->len };
	l.l_type = d->type == 1 ? F_RDLCK : d->type == 3 ? F_WRLCK : F_UNLCK;
	int r = fcntl (fd, cmd == 7 ? F_GETLK : cmd == 8 ? F_SETLK : F_SETLKW, &l);
	if (cmd == 7 && !r)
	  *d = (struct d_flock) { l.l_start, l.l_len, l.l_pid,
				  l.l_type == F_RDLCK ? 1 : l.l_type == F_WRLCK ? 3 : 2,
				  l.l_whence };
	return ret (r);
      }
    default: return faili (22);
    }
}

struct d_stat
{
  int dev; u16 mode, nlink; u64 ino; u32 uid, gid; int rdev, pad;
  struct timespec atime, mtime, ctime, birthtime;
  s64 size, blocks; int blksize; u32 flags, gen; int spare; s64 qspare[2];
};
_Static_assert (sizeof (struct d_stat) == 144, "stat");

static long
stat_out (int r, struct stat *s, struct d_stat *d)
{
  if (r < 0) return ret (r);
  memset (d, 0xa5, sizeof *d);
  d->dev = (int) s->st_dev; d->mode = (u16) s->st_mode; d->nlink = (u16) s->st_nlink;
  d->ino = s->st_ino; d->uid = s->st_uid; d->gid = s->st_gid; d->rdev = (int) s->st_rdev;
  d->atime = s->st_atim; d->mtime = s->st_mtim; d->ctime = s->st_ctim;
  d->birthtime = s->st_ctim; d->size = s->st_size; d->blocks = s->st_blocks;
  d->blksize = (int) s->st_blksize; d->flags = 0; d->gen = 0;
  return ret (0);
}
static long x_fstatat (int fd, const char *p, struct d_stat *d, int f)
{ struct stat s; char b[64]; return stat_out (fstatat (at (fd), device (p, b), &s, at_flags (f)), &s, d); }
static long x_stat (const char *p, struct d_stat *d) { return x_fstatat (-2, p, d, 0); }
static long x_lstat (const char *p, struct d_stat *d) { return x_fstatat (-2, p, d, 0x20); }
static long x_fstat (int fd, struct d_stat *d)
{ struct stat s; return stat_out (fstat (fd, &s), &s, d); }

static long x_faccessat (int fd, const char *p, int m, int f)
{ char b[64]; return ret (faccessat (at (fd), device (p, b), m, at_flags (f))); }
static long x_unlinkat (int fd, const char *p, int f) { return ret (unlinkat (at (fd), p, at_flags (f))); }
static long x_mkdirat (int fd, const char *p, u16 m) { return ret (mkdirat (at (fd), p, m)); }
static long x_fchownat (int fd, const char *p, u32 u, u32 g, int f)
{ return ret (fchownat (at (fd), p, u, g, at_flags (f))); }
static long x_fchmodat (int fd, const char *p, u16 m, int f)
{ return ret (fchmodat (at (fd), p, m, at_flags (f))); }
static long x_renameat (int a, const char *p, int b, const char *q)
{ return ret (renameat (at (a), p, at (b), q)); }
static long x_renameatx_np (int a, const char *p, int b, const char *q, u32 f)
{ return ret (renameat2 (at (a), p, at (b), q, (f & 4 ? RENAME_NOREPLACE : 0) | (f & 2 ? RENAME_EXCHANGE : 0))); }
static long x_linkat (int a, const char *p, int b, const char *q, int f)
{ return ret (linkat (at (a), p, at (b), q, at_flags (f))); }
static long x_symlinkat (const char *t, int fd, const char *p) { return ret (symlinkat (t, at (fd), p)); }
static long x_readlinkat (int fd, const char *p, char *b, size_t n) { return ret64 (readlinkat (at (fd), p, b, n)); }
static long x_readlink (const char *p, char *b, size_t n)
{ char d[64]; return ret64 (readlink (device (p, d), b, n)); }

static int
times (const struct timespec *d, struct timespec *l)
{
  if (!d) return 0;
  for (int i = 0; i < 2; i++)
    {
      l[i] = d[i];
      if (d[i].tv_nsec == -1) l[i].tv_nsec = UTIME_NOW;
      else if (d[i].tv_nsec == -2) l[i].tv_nsec = UTIME_OMIT;
      else if (d[i].tv_nsec < 0 || d[i].tv_nsec >= 1000000000) l[i].tv_nsec = 1999999999;
    }
  return 1;
}
static long x_utimensat (int fd, const char *p, const struct timespec *t, int f)
{ struct timespec l[2]; return ret (utimensat (at (fd), p, times (t, l) ? l : 0, at_flags (f))); }
static long x_futimens (int fd, const struct timespec *t)
{ struct timespec l[2]; return ret (futimens (fd, times (t, l) ? l : 0)); }

struct d_timeval { s64 sec; int usec, pad; };
static struct timeval tv_in (const struct d_timeval *d) { return (struct timeval) { d->sec, d->usec }; }
static struct d_timeval tv_out (struct timeval t)
{ return (struct d_timeval) { t.tv_sec, (int) t.tv_usec, 0x5a5a5a5a }; }

static long x_utimes (const char *p, const struct d_timeval *d)
{
  struct timeval t[2];
  if (d) t[0] = tv_in (d), t[1] = tv_in (d + 1);
  return ret (utimes (p, d ? t : 0));
}

static long x_close (int fd) { return ret (close (fd)); }
static long x_read (int fd, void *b, size_t n) { return ret64 (read (fd, b, n)); }
static long x_write (int fd, const void *b, size_t n) { return ret64 (write (fd, b, n)); }
static long x_pread (int fd, void *b, size_t n, off_t o) { return ret64 (pread (fd, b, n, o)); }
static long x_pwrite (int fd, const void *b, size_t n, off_t o) { return ret64 (pwrite (fd, b, n, o)); }
static long x_readv (int fd, const struct iovec *v, int n) { return ret64 (readv (fd, v, n)); }
static long x_writev (int fd, const struct iovec *v, int n) { return ret64 (writev (fd, v, n)); }
static long x_lseek (int fd, off_t o, int w) { return ret64 (lseek (fd, o, w)); }
static long x_dup (int fd) { return ret (dup (fd)); }
static long x_dup2 (int a, int b) { return ret (dup2 (a, b)); }
static long x_pipe (int *p) { return ret (pipe (p)); }
static long x_flock (int fd, int op) { return ret (flock (fd, op)); }
static long x_fsync (int fd) { return ret (fsync (fd)); }
static void x_sync (void) { sync (); }
static long x_truncate (const char *p, off_t n) { return ret (truncate (p, n)); }
static long x_ftruncate (int fd, off_t n) { return ret (ftruncate (fd, n)); }
static long x_chdir (const char *p) { return ret (chdir (p)); }
static long x_fchdir (int fd) { return ret (fchdir (fd)); }
static long x_chroot (const char *p) { return ret (chroot (p)); }
static long x_rename (const char *a, const char *b) { return ret (rename (a, b)); }
static long x_mkdir (const char *p, u16 m) { return ret (mkdir (p, m)); }
static long x_rmdir (const char *p) { return ret (rmdir (p)); }
static long x_unlink (const char *p) { return ret (unlink (p)); }
static long x_symlink (const char *t, const char *p) { return ret (symlink (t, p)); }
static long x_chmod (const char *p, u16 m) { return ret (chmod (p, m)); }
static long x_fchmod (int fd, u16 m) { return ret (fchmod (fd, m)); }
static long x_chown (const char *p, u32 u, u32 g) { return ret (chown (p, u, g)); }
static long x_fchown (int fd, u32 u, u32 g) { return ret (fchown (fd, u, g)); }
static long x_lchown (const char *p, u32 u, u32 g) { return ret (lchown (p, u, g)); }
static long x_umask (u16 m) { return ret (umask (m)); }
static char *x_getcwd (char *b, size_t n)
{ char *r = getcwd (b, n); if (!r) ret (-1); return r; }
static char *x_realpath (const char *p, char *b)
{ char *r = realpath (p, b); if (!r) ret (-1); return r; }
static long x__NSGetExecutablePath (char *b, u32 *n)
{
  u32 need = (u32) strlen (program) + 1;
  if (*n < need) { *n = need; return -1; }
  strcpy (b, program);
  return ret (0);
}

struct d_dirent { u64 ino, seekoff; u16 reclen, namlen; u8 type; char name[1024]; };
struct d_dir { u64 magic; DIR *dir; struct d_dirent entry; };
#define DIR_MAGIC 0xd1d1d1d1d1d1d1d1ul

static struct d_dir *
dir_check (struct d_dir *d)
{
  if (((u64) d & 7) || d->magic != DIR_MAGIC) die ("not a DIR: %p", (void *) d);
  return d;
}
static struct d_dir *x_fdopendir (int fd)
{
  DIR *dir = fdopendir (fd);
  if (!dir) { ret (-1); return 0; }
  struct d_dir *d = malloc (sizeof *d);
  d->magic = DIR_MAGIC; d->dir = dir;
  return d;
}
static struct d_dirent *x_readdir (struct d_dir *d)
{
  dir_check (d);
  errno = 0;
  struct dirent *e = readdir (d->dir);
  if (!e) { if (errno) ret (-1); return 0; }
  memset (&d->entry, 0xa5, sizeof d->entry);
  d->entry.ino = e->d_ino; d->entry.namlen = (u16) strlen (e->d_name);
  d->entry.reclen = (u16) ((21 + d->entry.namlen + 1 + 7) & ~7); d->entry.type = e->d_type;
  strcpy (d->entry.name, e->d_name);
  return &d->entry;
}
_Static_assert (offsetof (struct d_dirent, name) == 21, "dirent");
static void x_rewinddir (struct d_dir *d) { rewinddir (dir_check (d)->dir); }
static long x_closedir (struct d_dir *d)
{ int r = closedir (dir_check (d)->dir); d->magic = 0; free (d); return ret (r); }

/* ---- Memory ---- */

static struct { u64 start, size; } jit[256];
static __thread int jit_writable;

static void
jit_protect (void)
{
  for (size_t i = 0; i < COUNT (jit); i++)
    if (jit[i].size)
      mprotect ((void *) jit[i].start, jit[i].size,
		PROT_READ | (jit_writable ? PROT_WRITE : PROT_EXEC));
}
static void x_pthread_jit_write_protect_np (int enabled)
{ jit_writable = !enabled; jit_protect (); }
static void x_sys_icache_invalidate (void *p, size_t n)
{ __builtin___clear_cache ((char *) p, (char *) p + n); }

static void *
x_mmap (u64 addr, size_t size, int prot, int flags, int fd, off_t off)
{
  size_t whole = (size + PAGE - 1) & ~(PAGE - 1);
  int l = flags & 3;
  if (flags & ~(3 | 0x10 | 0x40 | 0x800 | 0x1000)) die ("mmap: unknown flags %#x", flags);
  if (!size || ((u64) off & (PAGE - 1)) || !(flags & 3)) return (void *) fail (22);
  if ((prot & 6) == 6 && !(flags & 0x800)) return (void *) fail (13);
  if ((flags & 0x800) && ((flags & 0x1010) != 0x1000 || (flags & 1))) return (void *) fail (22);
  if (flags & 0x40) l |= MAP_NORESERVE;
  if (flags & 0x1000)
    {
      if (fd != -1) die ("mmap: MAP_ANON with descriptor %d", fd);
      l |= MAP_ANONYMOUS;
    }
  if (flags & 0x10)
    {
      if (addr & (PAGE - 1)) return (void *) fail (22);
      return (void *) ret64 ((long) mmap ((void *) addr, size, prot, l | MAP_FIXED, fd, off));
    }
  /* Reserve, so that the result has the alignment of macOS.  */
  void *room = mmap ((void *) (addr & ~(PAGE - 1)), whole + PAGE, PROT_NONE,
		     MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
  if (room == MAP_FAILED) return (void *) ret64 (-1);
  u64 r = (u64) room, start = (r + PAGE - 1) & ~(PAGE - 1);
  if (start > r) munmap (room, start - r);
  if (r + whole + PAGE > start + whole)
    munmap ((void *) (start + whole), r + PAGE - start);
  int p = flags & 0x800 ? PROT_READ | (jit_writable ? PROT_WRITE : PROT_EXEC) : prot;
  if (mmap ((void *) start, size, p, l | MAP_FIXED, fd, off) == MAP_FAILED)
    {
      int e = errno;
      munmap ((void *) start, whole);
      errno = e;
      return (void *) ret64 (-1);
    }
  if (flags & 0x800)
    for (size_t i = 0; ; i++)
      {
	if (i == COUNT (jit)) die ("too many MAP_JIT mappings");
	if (!jit[i].size) { jit[i].start = start; jit[i].size = whole; break; }
      }
  return (void *) start;
}
static long x_munmap (u64 addr, size_t size)
{
  if ((addr & (PAGE - 1)) || !size) return faili (22);
  size = (size + PAGE - 1) & ~(PAGE - 1);
  for (size_t i = 0; i < COUNT (jit); i++)
    if (jit[i].size && jit[i].start == addr) jit[i].size = 0;
  return ret (munmap ((void *) addr, size));
}
static long x_mprotect (u64 addr, size_t size, int prot)
{
  if (addr & (PAGE - 1)) return faili (22);
  if ((prot & 6) == 6) return faili (13);
  return ret (mprotect ((void *) addr, (size + PAGE - 1) & ~(PAGE - 1), prot));
}
static void *x_memset (void *p, int c, size_t n) { return memset (p, c, n); }

/* ---- Time ---- */

static clockid_t
clock_in (int id)
{
  switch (id)
    {
    case 0: return CLOCK_REALTIME; case 4: return CLOCK_MONOTONIC_RAW;
    case 6: return CLOCK_MONOTONIC; case 12: return CLOCK_PROCESS_CPUTIME_ID;
    case 16: return CLOCK_THREAD_CPUTIME_ID; default: return -1;
    }
}
static long x_clock_gettime (int id, struct timespec *t)
{ return clock_in (id) < 0 ? faili (22) : ret (clock_gettime (clock_in (id), t)); }
static long x_clock_getres (int id, struct timespec *t)
{ return clock_in (id) < 0 ? faili (22) : ret (clock_getres (clock_in (id), t)); }
static long x_gettimeofday (struct d_timeval *d, void *z)
{ struct timeval t; int r = gettimeofday (&t, 0); (void) z; if (d) *d = tv_out (t); return ret (r); }
static long x_nanosleep (const struct timespec *a, struct timespec *b) { return ret (nanosleep (a, b)); }
struct d_itimer { struct d_timeval interval, value; };
static long x_setitimer (int w, const struct d_itimer *n, struct d_itimer *o)
{
  struct itimerval a, b;
  if (n) a.it_interval = tv_in (&n->interval), a.it_value = tv_in (&n->value);
  int r = setitimer (w, n ? &a : 0, &b);
  if (o && !r) o->interval = tv_out (b.it_interval), o->value = tv_out (b.it_value);
  return ret (r);
}
static long x_getitimer (int w, struct d_itimer *o)
{
  struct itimerval b; int r = getitimer (w, &b);
  if (!r) o->interval = tv_out (b.it_interval), o->value = tv_out (b.it_value);
  return ret (r);
}
static long x_alarm (u32 n) { return ret (alarm (n)); }

/* ---- Signals ---- */

static const u8 signal_linux[32] = {
  [1] = SIGHUP, [2] = SIGINT, [3] = SIGQUIT, [4] = SIGILL, [5] = SIGTRAP, [6] = SIGABRT,
  [8] = SIGFPE, [9] = SIGKILL, [10] = SIGBUS, [11] = SIGSEGV, [12] = SIGSYS, [13] = SIGPIPE,
  [14] = SIGALRM, [15] = SIGTERM, [16] = SIGURG, [17] = SIGSTOP, [18] = SIGTSTP,
  [19] = SIGCONT, [20] = SIGCHLD, [21] = SIGTTIN, [22] = SIGTTOU, [23] = SIGIO,
  [24] = SIGXCPU, [25] = SIGXFSZ, [26] = SIGVTALRM, [27] = SIGPROF, [28] = SIGWINCH,
  [30] = SIGUSR1, [31] = SIGUSR2 };
static int signal_in (int d) { return d > 0 && d < 32 ? signal_linux[d] : 0; }
static int
signal_out (int l)
{
  for (int i = 1; i < 32; i++) if (l && signal_linux[i] == l) return i;
  return l ? 7 : 0;
}
static sigset_t set_in (const u32 *d)
{
  sigset_t s; sigemptyset (&s);
  for (int i = 1; i < 32; i++) if ((*d >> (i - 1) & 1) && signal_linux[i]) sigaddset (&s, signal_linux[i]);
  return s;
}
static u32 set_out (const sigset_t *s)
{
  u32 d = 0;
  for (int i = 1; i < 32; i++) if (signal_linux[i] && sigismember (s, signal_linux[i]) == 1) d |= 1u << (i - 1);
  return d;
}
struct d_sigaction { u64 handler; u32 mask; int flags; };
static struct d_sigaction actions[32];
static void on_signal (int l, siginfo_t *info, void *context)
{ int d = signal_out (l); ((void (*) (int, void *, void *)) actions[d].handler) (d, info, context); }
static long x_sigaction (int d, const struct d_sigaction *n, struct d_sigaction *o)
{
  int l = signal_in (d);
  struct sigaction a = { 0 }, b;
  if (!l || ((d == 9 || d == 17) && n)) return faili (22);
  if (n)
    {
      if (n->flags & ~0x7f) die ("sigaction: unknown flags %#x", n->flags);
      a.sa_mask = set_in (&n->mask);
      a.sa_flags = SA_SIGINFO | (n->flags & 1 ? SA_ONSTACK : 0) | (n->flags & 2 ? SA_RESTART : 0)
		   | (n->flags & 4 ? (int) SA_RESETHAND : 0) | (n->flags & 8 ? SA_NOCLDSTOP : 0)
		   | (n->flags & 16 ? SA_NODEFER : 0) | (n->flags & 32 ? SA_NOCLDWAIT : 0);
      if (n->handler < 2) { a.sa_flags &= ~SA_SIGINFO; a.sa_handler = n->handler ? SIG_IGN : SIG_DFL; }
      else a.sa_sigaction = on_signal;
    }
  struct d_sigaction before = actions[d];
  if (n) actions[d] = *n;
  int r = sigaction (l, n ? &a : 0, &b);
  if (r) actions[d] = before;
  if (!r && o)
    {
      *o = before;
      /* An action inherited from the parent process.  */
      if (!before.handler && b.sa_handler == SIG_IGN) o->handler = 1;
    }
  return ret (r);
}
static long x_pthread_sigmask (int how, const u32 *n, u32 *o)
{
  sigset_t a, b;
  if (how < 1 || how > 3) return 22;
  if (n) a = set_in (n);
  int r = pthread_sigmask (how - 1, n ? &a : 0, &b);
  if (!r && o) *o = set_out (&b);
  return ret (errno_to_darwin (r));
}
static long x_sigpending (u32 *o) { sigset_t s; int r = sigpending (&s); if (!r) *o = set_out (&s); return ret (r); }
static long x_sigsuspend (const u32 *n) { sigset_t s = set_in (n); return ret (sigsuspend (&s)); }
static long x_kill (int pid, int d)
{ return d && !signal_in (d) ? faili (22) : ret (kill (pid, signal_in (d))); }

/* ---- Processes ---- */

static int
status_out (int s)
{
  if (WIFSTOPPED (s)) return 0x7f | signal_out (WSTOPSIG (s)) << 8;
  if (WIFSIGNALED (s)) return signal_out (WTERMSIG (s)) | (s & 0x80);
  if (WIFCONTINUED (s)) return 0x7f | 19 << 8;
  return s;
}
struct d_rusage { struct d_timeval utime, stime; long rest[14]; };
static void rusage_out (const struct rusage *l, struct d_rusage *d)
{
  d->utime = tv_out (l->ru_utime); d->stime = tv_out (l->ru_stime);
  memcpy (d->rest, &l->ru_maxrss, sizeof d->rest);
  d->rest[0] *= 1024;
}
static long x_wait4 (int pid, int *st, int o, struct d_rusage *d)
{
  struct rusage u; int s;
  if (o & ~(1 | 2 | 0x10)) return faili (22);
  int r = wait4 (pid, &s, (o & 1 ? WNOHANG : 0) | (o & 2 ? WUNTRACED : 0) | (o & 0x10 ? WCONTINUED : 0), &u);
  if (r > 0) { if (st) *st = status_out (s); if (d) rusage_out (&u, d); }
  return ret (r);
}
static long x_getrusage (int w, struct d_rusage *d)
{ struct rusage u; int r = getrusage (w, &u); if (!r) rusage_out (&u, d); return ret (r); }
static long x_fork (void) { return ret (fork ()); }

static long
x_execve (const char *path, char **argv, char **envp)
{
  u32 magic = 0;
  int fd = open (path, O_RDONLY), n = 0;
  if (fd >= 0) { if (read (fd, &magic, 4) != 4) magic = 0; close (fd); }
  const char *qemu = getenv ("MACHO_RUN_QEMU");
  if (magic != 0xfeedfacf || !qemu || access (path, X_OK))
    return ret (execve (path, argv, envp));
  while (argv && argv[n]) n++;
  char **a = calloc ((size_t) n + 6, sizeof *a);
  a[0] = (char *) qemu; a[1] = self; a[2] = "-a"; a[3] = n ? argv[0] : (char *) path; a[4] = (char *) path;
  for (int i = 1; i < n; i++) a[4 + i] = argv[i];
  return ret (execve (qemu, a, envp));
}
static void x__exit (int c);
static long x_getpid (void) { return ret (getpid ()); }
static long x_getppid (void) { return ret (getppid ()); }
static long x_getuid (void) { return ret (getuid ()); }
static long x_geteuid (void) { return ret (geteuid ()); }
static long x_getgid (void) { return ret (getgid ()); }
static long x_getegid (void) { return ret (getegid ()); }
static long x_setuid (u32 u) { return ret (setuid (u)); }
static long x_setgid (u32 u) { return ret (setgid (u)); }
static long x_getgroups (int n, u32 *g) { return ret (getgroups (n, g)); }
static long x_getpgrp (void) { return ret (getpgrp ()); }
static long x_getpgid (int p) { return ret (getpgid (p)); }
static long x_setpgid (int p, int g) { return ret (setpgid (p, g)); }
static long x_getsid (int p) { return ret (getsid (p)); }
static long x_setsid (void) { return ret (setsid ()); }
static long x_getpriority (int a, u32 b) { errno = 0; int r = getpriority (a, b); if (errno) ret (-1); return (long) (0x5a5a5a5a00000000ul | (u32) r); }
static long x_setpriority (int a, u32 b, int c) { return ret (setpriority (a, b, c)); }
static long x_sched_yield (void) { return ret (sched_yield ()); }
static int
limit_in (int r)
{
  switch (r)
    {
    case 0: case 1: case 2: case 3: case 4: return r;
    case 5: return RLIMIT_AS; case 6: return RLIMIT_MEMLOCK;
    case 7: return RLIMIT_NPROC; case 8: return RLIMIT_NOFILE; default: return -1;
    }
}
#define D_INFINITY 0x7ffffffffffffffful
static long x_getrlimit (int r, u64 *d)
{
  struct rlimit l;
  if (limit_in (r) < 0) return faili (22);
  int s = getrlimit (limit_in (r), &l);
  d[0] = l.rlim_cur == RLIM_INFINITY ? D_INFINITY : l.rlim_cur;
  d[1] = l.rlim_max == RLIM_INFINITY ? D_INFINITY : l.rlim_max;
  return ret (s);
}
static long x_setrlimit (int r, const u64 *d)
{
  struct rlimit l = { d[0] == D_INFINITY ? RLIM_INFINITY : d[0], d[1] == D_INFINITY ? RLIM_INFINITY : d[1] };
  if (limit_in (r) < 0 || d[0] > D_INFINITY || d[1] > D_INFINITY) return faili (22);
  return ret (setrlimit (limit_in (r), &l));
}
static long x_uname (char *d)
{
  struct utsname u;
  uname (&u);
  memset (d, 0, 1280);
  strcpy (d, "Darwin"); strcpy (d + 256, u.nodename); strcpy (d + 512, "21.6.0");
  strcpy (d + 768, "Darwin Kernel Version 21.6.0 (macho-run)"); strcpy (d + 1024, "arm64");
  return ret (0);
}
static void x_arc4random_buf (void *b, size_t n)
{ while (n) { ssize_t r = getrandom (b, n, 0); if (r > 0) b = (char *) b + r, n -= (size_t) r; } }

/* ---- Terminals ---- */

struct d_termios { u64 iflag, oflag, cflag, lflag; u8 cc[20]; u32 pad; u64 ispeed, ospeed; };
_Static_assert (sizeof (struct d_termios) == 72, "termios");
static const struct { char field; u64 d; u32 l; } tio[] = {
  { 'i', 1, IGNBRK }, { 'i', 2, BRKINT }, { 'i', 4, IGNPAR }, { 'i', 8, PARMRK }, { 'i', 16, INPCK },
  { 'i', 32, ISTRIP }, { 'i', 64, INLCR }, { 'i', 128, IGNCR }, { 'i', 256, ICRNL }, { 'i', 0x200, IXON },
  { 'i', 0x400, IXOFF }, { 'i', 0x800, IXANY }, { 'i', 0x2000, IMAXBEL }, { 'i', 0x4000, IUTF8 },
  { 'o', 1, OPOST }, { 'o', 2, ONLCR }, { 'o', 4, XTABS }, { 'o', 0x10, OCRNL }, { 'o', 0x20, ONOCR },
  { 'o', 0x40, ONLRET },
  { 'c', 0x100, CS6 }, { 'c', 0x200, CS7 }, { 'c', 0x400, CSTOPB }, { 'c', 0x800, CREAD },
  { 'c', 0x1000, PARENB }, { 'c', 0x2000, PARODD }, { 'c', 0x4000, HUPCL }, { 'c', 0x8000, CLOCAL },
  { 'l', 1, ECHOKE }, { 'l', 2, ECHOE }, { 'l', 4, ECHOK }, { 'l', 8, ECHO }, { 'l', 0x10, ECHONL },
  { 'l', 0x20, ECHOPRT }, { 'l', 0x40, ECHOCTL }, { 'l', 0x80, ISIG }, { 'l', 0x100, ICANON },
  { 'l', 0x400, IEXTEN }, { 'l', 0x400000, TOSTOP }, { 'l', 0x800000, FLUSHO },
  { 'l', 0x20000000, PENDIN }, { 'l', 0x80000000, NOFLSH } };
static const u8 cc_linux[20] = { VEOF, VEOL, VEOL2, VERASE, VWERASE, VKILL, VREPRINT, 255, VINTR, VQUIT,
				 VSUSP, 255, VSTART, VSTOP, VLNEXT, VDISCARD, VMIN, VTIME, 255, 255 };
#define FIELD(s, c, p) (*((c) == 'i' ? &(s)->p##iflag : (c) == 'o' ? &(s)->p##oflag : (c) == 'c' ? &(s)->p##cflag : &(s)->p##lflag))
static long x_tcgetattr (int fd, struct d_termios *d)
{
  struct termios l;
  if (tcgetattr (fd, &l)) return ret (-1);
  memset (d, 0xa5, sizeof *d);
  d->iflag = d->oflag = d->cflag = d->lflag = 0;
  for (size_t i = 0; i < COUNT (tio); i++)
    if ((FIELD (&l, tio[i].field, c_) & tio[i].l) == tio[i].l) FIELD (d, tio[i].field, ) |= tio[i].d;
  for (int i = 0; i < 20; i++)
    if (cc_linux[i] != 255)
      d->cc[i] = !l.c_cc[cc_linux[i]] && i != 16 && i != 17 ? 255 : l.c_cc[cc_linux[i]];
  d->ispeed = d->ospeed = cfgetospeed (&l) == B9600 ? 9600 : 38400;
  return ret (0);
}
static long x_tcsetattr (int fd, int how, const struct d_termios *d)
{
  struct termios l;
  if (how < 0 || how > 2) return faili (22);
  if (tcgetattr (fd, &l)) return ret (-1);
  for (size_t i = 0; i < COUNT (tio); i++)
    if (FIELD (d, tio[i].field, ) & tio[i].d) FIELD (&l, tio[i].field, c_) |= tio[i].l;
    else FIELD (&l, tio[i].field, c_) &= ~tio[i].l;
  for (int i = 0; i < 20; i++)
    if (cc_linux[i] != 255) l.c_cc[cc_linux[i]] = d->cc[i] == 255 && i != 16 && i != 17 ? 0 : d->cc[i];
  if (d->ospeed != 9600 && d->ospeed != 38400) die ("tcsetattr: speed %lu", (long) d->ospeed);
  return ret (tcsetattr (fd, how, &l));
}
static long x_tcgetsid (int fd) { return ret (tcgetsid (fd)); }
static long x_tcdrain (int fd) { return ret (tcdrain (fd)); }
static long x_tcsendbreak (int fd, int n) { return ret (tcsendbreak (fd, n)); }
static long x_tcflush (int fd, int q) { return q < 1 || q > 3 ? faili (22) : ret (tcflush (fd, q - 1)); }
static long x_grantpt (int fd) { return ret (grantpt (fd)); }
static long x_unlockpt (int fd) { return ret (unlockpt (fd)); }
static char *x_ptsname (int fd)
{
  static char name[32]; char *l = ptsname (fd);
  if (!l) { ret (-1); return 0; }
  sprintf (name, "/dev/ttys%03d", atoi (l + 9));
  return name;
}

long
c_ioctl (int fd, u64 request, long arg)
{
  switch ((u32) request)
    {
    case 0x40087468: return ret (ioctl (fd, TIOCGWINSZ, arg));
    case 0x80087467: return ret (ioctl (fd, TIOCSWINSZ, arg));
    case 0x20007461: return ret (ioctl (fd, TIOCSCTTY, 0));
    case 0x20007471: return ret (ioctl (fd, TIOCNOTTY, 0));
    case 0x40047477: return ret (ioctl (fd, TIOCGPGRP, arg));
    case 0x80047476: return ret (ioctl (fd, TIOCSPGRP, arg));
    case 0x4004667f: return ret (ioctl (fd, FIONREAD, arg));
    case 0x8004667e: return ret (ioctl (fd, FIONBIO, arg));
    default: die ("ioctl: unknown request %#lx", (long) request);
    }
}

/* ---- Waiting and sockets ---- */

static long x_poll (struct pollfd *p, u32 n, int timeout)
{
  int bad = 0;
  for (u32 i = 0; i < n; i++)
    {
      if (p[i].events & ~(1 | 2 | 4 | 8 | 16 | 32 | 64 | 128 | 256)) die ("poll: events %#x", p[i].events);
      if (p[i].fd >= 0 && isatty (p[i].fd)) bad++;
    }
  int r = poll (p, n, bad ? 0 : timeout);
  if (r >= 0 && bad)
    {
      r = 0;
      for (u32 i = 0; i < n; i++)
	{ if (p[i].fd >= 0 && isatty (p[i].fd)) p[i].revents = 0x20; r += p[i].revents != 0; }
    }
  return ret (r);
}
static long x_select (int n, void *a, void *b, void *c, struct d_timeval *d)
{
  struct timeval t; if (d) { if (d->usec < 0 || d->usec > 999999) return faili (22); t = tv_in (d); }
  return ret (select (n, a, b, c, d ? &t : 0));
}

static socklen_t
address_in (const u8 *d, u32 n, struct sockaddr_storage *l)
{
  if (n < 2 || n > sizeof *l) { errno = EINVAL; return 0; }
  memset (l, 0, sizeof *l);
  memcpy (l, d, n);
  l->ss_family = d[1] == 30 ? AF_INET6 : d[1];
  if (d[1] == 1)
    {
      if (n > 106) { errno = ENAMETOOLONG; return 0; }
      return (socklen_t) (2 + strnlen ((char *) d + 2, n - 2) + 1);
    }
  return n;
}
static void
address_out (const struct sockaddr_storage *l, socklen_t n, u8 *d, u32 *size)
{
  u8 own[sizeof *l];
  memcpy (own, l, sizeof own);
  if (n < 2) n = 2, memset (own, 0, 2);
  own[1] = (u8) (l->ss_family == AF_INET6 ? 30 : l->ss_family); own[0] = (u8) n;
  memcpy (d, own, n < *size ? n : *size);
  *size = n;
}
static int family_in (int f) { return f == 30 ? AF_INET6 : f == 1 || f == 2 ? f : -1; }
static long x_socket (int f, int t, int p)
{ if (t & ~15) die ("socket: type %#x", t); if (family_in (f) < 0) return faili (47); return ret (socket (family_in (f), t, p)); }
static long x_socketpair (int f, int t, int p, int *v)
{ if (t & ~15) die ("socketpair: type %#x", t); return ret (socketpair (family_in (f), t, p, v)); }
static long x_connect (int fd, const u8 *d, u32 n)
{ struct sockaddr_storage l; socklen_t k = address_in (d, n, &l); return ret (k ? connect (fd, (void *) &l, k) : -1); }
static long x_bind (int fd, const u8 *d, u32 n)
{ struct sockaddr_storage l; socklen_t k = address_in (d, n, &l); return ret (k ? bind (fd, (void *) &l, k) : -1); }
static long x_listen (int fd, int n) { return ret (listen (fd, n)); }
static long x_shutdown (int fd, int n) { return ret (shutdown (fd, n)); }
static long x_accept (int fd, u8 *d, u32 *n)
{
  struct sockaddr_storage l; socklen_t k = sizeof l;
  int r = accept (fd, (void *) &l, &k);
  /* The new socket inherits the flags on macOS.  */
  if (r >= 0) fcntl (r, F_SETFL, fcntl (fd, F_GETFL) & O_NONBLOCK);
  if (r >= 0 && d) address_out (&l, k, d, n);
  return ret (r);
}
static long x_getsockname (int fd, u8 *d, u32 *n)
{ struct sockaddr_storage l; socklen_t k = sizeof l; int r = getsockname (fd, (void *) &l, &k); if (!r) address_out (&l, k, d, n); return ret (r); }
static long x_getpeername (int fd, u8 *d, u32 *n)
{ struct sockaddr_storage l; socklen_t k = sizeof l; int r = getpeername (fd, (void *) &l, &k); if (!r) address_out (&l, k, d, n); return ret (r); }
static int message_flags (int f)
{
  if (f & ~(1 | 2 | 0x40 | 0x80)) die ("message flags %#x", f);
  return (f & 3) | (f & 0x40 ? MSG_WAITALL : 0) | (f & 0x80 ? MSG_DONTWAIT : 0);
}
static long x_sendto (int fd, const void *b, size_t s, int f, const u8 *d, u32 n)
{
  struct sockaddr_storage l; socklen_t k = d ? address_in (d, n, &l) : 0;
  if (d && !k) return ret64 (-1);
  return ret64 (sendto (fd, b, s, message_flags (f), d ? (void *) &l : 0, k));
}
static long x_recvfrom (int fd, void *b, size_t s, int f, u8 *d, u32 *n)
{
  struct sockaddr_storage l = { 0 }; socklen_t k = sizeof l;
  ssize_t r = recvfrom (fd, b, s, message_flags (f), (void *) &l, &k);
  if (r >= 0 && d) address_out (&l, k, d, n);
  return ret64 (r);
}
static int
option_in (int level, int name, int *l)
{
  static const int map[][2] = { { 4, SO_REUSEADDR }, { 8, SO_KEEPALIVE }, { 0x20, SO_BROADCAST },
    { 0x200, SO_REUSEPORT }, { 0x1001, SO_SNDBUF }, { 0x1002, SO_RCVBUF }, { 0x1005, SO_SNDTIMEO },
    { 0x1006, SO_RCVTIMEO }, { 0x1007, SO_ERROR }, { 0x1008, SO_TYPE }, { 0x1080, SO_LINGER } };
  if (level == 0xffff)
    {
      *l = SOL_SOCKET;
      for (size_t i = 0; i < COUNT (map); i++) if (map[i][0] == name) return map[i][1];
    }
  else if (level == 6 && name == 1) { *l = IPPROTO_TCP; return TCP_NODELAY; }
  else if (level == 41 && name == 27) { *l = IPPROTO_IPV6; return IPV6_V6ONLY; }
  die ("socket option %#x %#x", level, name);
}
static long x_setsockopt (int fd, int level, int name, const void *v, u32 n)
{ int l, o = option_in (level, name, &l); return ret (setsockopt (fd, l, o, v, n)); }
static long x_getsockopt (int fd, int level, int name, void *v, u32 *n)
{
  int l, o = option_in (level, name, &l), r = getsockopt (fd, l, o, v, n);
  if (!r && l == SOL_SOCKET && o == SO_ERROR) *(int *) v = errno_to_darwin (*(int *) v);
  return ret (r);
}

/* ---- Threads ---- */

struct d_attr { long magic; int detached; u64 stack, size; };
#define ATTR_MAGIC 0x54485241
static struct d_attr *attr (struct d_attr *a)
{ if (a->magic != ATTR_MAGIC) die ("pthread_attr_t without pthread_attr_init"); return a; }
static long x_pthread_attr_init (struct d_attr *a)
{ memset (a, 0xa5, 64); *a = (struct d_attr) { ATTR_MAGIC, 0, 0, 0 }; return ret (0); }
static long x_pthread_attr_destroy (struct d_attr *a) { attr (a)->magic = 0; return ret (0); }
static long x_pthread_attr_setdetachstate (struct d_attr *a, int s)
{ if (s != 1 && s != 2) return ret (22); attr (a)->detached = s == 2; return ret (0); }
static long x_pthread_attr_setstack (struct d_attr *a, u64 p, u64 n)
{
  if ((p | n) & (PAGE - 1) || n < 16384) return ret (22);
  attr (a)->stack = p; a->size = n; return ret (0);
}
struct start { void *(*function) (void *); void *argument; u64 top; };
long on_stack (void *, void *, u64);
__asm__ (".text\n.globl on_stack\non_stack:\n stp x29, x30, [sp, #-16]!\n mov x29, sp\n"
	 " mov x9, x0\n mov x0, x1\n mov sp, x2\n blr x9\n mov sp, x29\n ldp x29, x30, [sp], #16\n ret\n");
static void *
thread_main (void *p)
{
  struct start s = *(struct start *) p;
  free (p);
  /* The C library here refuses a stack as small as macOS allows.  */
  return s.top ? (void *) on_stack ((void *) s.function, s.argument, s.top) : s.function (s.argument);
}
static long x_pthread_create (pthread_t *t, struct d_attr *a, void *(*f) (void *), void *x)
{
  struct start *s = malloc (sizeof *s);
  *s = (struct start) { f, x, a && attr (a)->stack ? a->stack + a->size : 0 };
  int r = pthread_create (t, 0, thread_main, s);
  if (!r && a && a->detached) pthread_detach (*t);
  return ret (errno_to_darwin (r));
}
static pthread_t x_pthread_self (void) { return pthread_self (); }
static long x_pthread_kill (pthread_t t, int d) { return ret (errno_to_darwin (pthread_kill (t, signal_in (d)))); }
static long x_pthread_threadid_np (pthread_t t, u64 *id)
{ if (t) die ("pthread_threadid_np of another thread"); *id = (u64) gettid (); return ret (0); }

/* ---- Imports ---- */

/* Apple's variadic calls: the first argument after the fixed ones is at SP.
   What the registers hold instead is garbage.  */
#define VARIADIC(name, reg)						\
  long v_##name (void);							\
  __asm__ (".text\n.globl v_" #name "\nv_" #name ":\n ldr " reg ", [sp]\n b c_" #name "\n")
VARIADIC (openat, "x3");
VARIADIC (fcntl, "x2");
VARIADIC (ioctl, "x2");

/* ---- sysctl and libproc, answered from the host's /proc. */

#define D_KINFO_PROC 648
#define D_TASKINFO 96

static void put32 (char *b, int off, u32 v) { memcpy (b + off, &v, 4); }
static void put64 (char *b, int off, u64 v) { memcpy (b + off, &v, 8); }

static long host_file (const char *path, char *b, size_t n)
{
  int fd = open (path, O_RDONLY);
  if (fd < 0) return -1;
  long got = 0, r;
  while (got < (long) n - 1 && (r = read (fd, b + got, n - 1 - got)) > 0) got += r;
  close (fd);
  b[got] = 0;
  return got;
}

/* The numeric fields of /proc/PID/stat after the state, from 0. */
static int host_stat (int pid, char *comm, char *state, long long *f)
{
  char path[64], text[1024];
  snprintf (path, sizeof path, "/proc/%d/stat", pid);
  if (host_file (path, text, sizeof text) <= 0) return 0;
  char *open_ = strchr (text, '('), *close_ = strrchr (text, ')');
  if (!open_ || !close_) return 0;
  *close_ = 0;
  snprintf (comm, 17, "%.16s", open_ + 1);
  *state = close_[2];
  char *p = close_ + 3;
  for (int i = 0; i < 22; i++) f[i] = strtoll (p, &p, 10);
  return 1;
}

static int answer (const void *value, size_t size, void *old, size_t *len)
{
  if (!old) { *len = size; return 0; }
  if (*len < size) return (int) fail (12);	/* ENOMEM */
  memcpy (old, value, size);
  *len = size;
  return 0;
}

static int x_sysctlbyname (const char *name, void *old, size_t *len, void *new_, size_t newlen)
{
  struct sysinfo si;
  char b[32] = { 0 };
  sysinfo (&si);
  if (!strcmp (name, "vm.loadavg"))
    {
      double l[3] = { 0, 0, 0 };
      getloadavg (l, 3);
      for (int i = 0; i < 3; i++) put32 (b, 4 * i, (u32) (l[i] * 2048));
      put64 (b, 16, 2048);
      return answer (b, 24, old, len);
    }
  if (!strcmp (name, "hw.memsize"))
    { put64 (b, 0, (u64) si.totalram * si.mem_unit); return answer (b, 8, old, len); }
  if (!strcmp (name, "hw.pagesize"))
    { put64 (b, 0, 16384); return answer (b, 8, old, len); }
  if (!strcmp (name, "vm.page_free_count"))
    { put32 (b, 0, (u32) ((u64) si.freeram * si.mem_unit / 16384)); return answer (b, 4, old, len); }
  if (!strcmp (name, "vm.swapusage"))
    {
      put64 (b, 0, (u64) si.totalswap * si.mem_unit);
      put64 (b, 8, (u64) si.freeswap * si.mem_unit);
      put64 (b, 16, (u64) (si.totalswap - si.freeswap) * si.mem_unit);
      put32 (b, 24, 16384);
      return answer (b, 32, old, len);
    }
  return (int) fail (2);	/* ENOENT */
}

static int x_sysctl (int *mib, unsigned int n, void *old, size_t *len, void *new_, size_t newlen)
{
  if (n == 3 && mib[0] == 1 && mib[1] == 14 && mib[2] == 0)	/* KERN_PROC_ALL */
    {
      DIR *d = opendir ("/proc");
      struct dirent *e;
      size_t used = 0;
      if (!d) return (int) fail (2);
      while ((e = readdir (d)))
	{
	  int pid = atoi (e->d_name);
	  if (pid <= 0) continue;
	  if (old && used + D_KINFO_PROC <= *len)
	    {
	      memset ((char *) old + used, 0, D_KINFO_PROC);
	      put32 ((char *) old + used, 40, pid);
	    }
	  used += D_KINFO_PROC;
	}
      closedir (d);
      if (old && used > *len) used = *len / D_KINFO_PROC * D_KINFO_PROC;
      *len = used;
      return 0;
    }
  if (n == 4 && mib[0] == 1 && mib[1] == 14 && mib[2] == 1)	/* KERN_PROC_PID */
    {
      char k[D_KINFO_PROC] = { 0 }, comm[17], state, path[64], status[4096];
      long long f[22];
      unsigned int uid[3] = { 0 }, gid[3] = { 0 };
      struct sysinfo si;
      if (!host_stat (mib[3], comm, &state, f)) { *len = 0; return 0; }
      snprintf (path, sizeof path, "/proc/%d/status", mib[3]);
      host_file (path, status, sizeof status);
      char *u = strstr (status, "\nUid:"), *g = strstr (status, "\nGid:");
      if (u) sscanf (u + 5, "%u %u %u", &uid[0], &uid[1], &uid[2]);
      if (g) sscanf (g + 5, "%u %u %u", &gid[0], &gid[1], &gid[2]);
      sysinfo (&si);
      put64 (k, 0, (u64) (time (NULL) - si.uptime + f[18] / sysconf (_SC_CLK_TCK)));
      k[36] = state == 'R' ? 2 : state == 'T' ? 4 : state == 'Z' ? 5 : 3;
      put32 (k, 40, mib[3]);
      k[242] = (char) f[15];
      memcpy (k + 243, comm, 16);
      put32 (k, 404, gid[2]);
      put32 (k, 420, uid[1]);
      put32 (k, 560, (u32) f[0]);
      put32 (k, 564, (u32) f[1]);
      put32 (k, 576, (u32) f[4]);
      return answer (k, D_KINFO_PROC, old, len);
    }
  if (n == 3 && mib[0] == 1 && mib[1] == 49)	/* KERN_PROCARGS2 */
    {
      static __thread char args[65536];
      char path[64], exe[4096];
      snprintf (path, sizeof path, "/proc/%d/exe", mib[2]);
      long e = readlink (path, exe, sizeof exe - 1);
      if (e < 0) return (int) fail (22);
      exe[e] = 0;
      snprintf (path, sizeof path, "/proc/%d/cmdline", mib[2]);
      long size = 4 + e + 8;	/* argc, the path, padding */
      memset (args, 0, sizeof args);
      memcpy (args + 4, exe, e);
      size = 4 + (e + 8) / 8 * 8;
      long got = host_file (path, args + size, sizeof args - size);
      if (got < 0) return (int) fail (22);
      int argc = 0;
      for (long i = 0; i < got; i++) if (!args[size + i]) argc++;
      put32 (args, 0, argc);
      return answer (args, size + got, old, len);
    }
  return (int) fail (2);
}

static int x_proc_pidinfo (int pid, int flavor, u64 arg, void *buffer, int size)
{
  char b[D_TASKINFO] = { 0 }, comm[17], state;
  long long f[22];
  if (!host_stat (pid, comm, &state, f)) { fail (3); return 0; }	/* ESRCH */
  if (flavor == 4 && size >= D_TASKINFO)	/* PROC_PIDTASKINFO */
    {
      put64 (b, 0, (u64) f[19]);
      put64 (b, 8, (u64) f[20] * sysconf (_SC_PAGESIZE));
      put32 (b, 84, (u32) f[16]);
      memcpy (buffer, b, D_TASKINFO);
      return D_TASKINFO;
    }
  fail (22);
  return 0;
}

static int x_proc_pidpath (int pid, char *buffer, u32 size)
{
  char path[64];
  snprintf (path, sizeof path, "/proc/%d/exe", pid);
  long n = readlink (path, buffer, size - 1);
  if (n < 0) { fail (3); return 0; }
  buffer[n] = 0;
  return (int) n;
}

static int x_proc_pid_rusage (int pid, int flavor, char *b)
{
  char comm[17], state;
  long long f[22];
  if (!host_stat (pid, comm, &state, f)) return (int) fail (3);
  u64 tick = 1000000000 / sysconf (_SC_CLK_TCK);
  memset (b, 0, 96);		/* rusage_info_v0 */
  put64 (b, 16, (u64) f[10] * tick);
  put64 (b, 24, (u64) f[11] * tick);
  put64 (b, 48, (u64) f[8]);
  return 0;
}

struct import { const char *name; void *function; int called; };
#define X(n) { "_" #n, (void *) x_##n, 0 }
#define V(n) { "_" #n, (void *) v_##n, 0 }
static struct import imports[] = {
#define L(n) { "_" #n, (void *) n, 0 }
  L (acos), L (asin), L (atan), L (atan2), L (ceil), L (cos), L (exp), L (floor), L (log), L (log10), L (log2),
  L (pow), L (rint), L (sin), L (sqrt), L (tan), L (trunc),
  X (__error), X (_exit), X (_NSGetExecutablePath), X (accept), X (alarm), X (arc4random_buf), X (bind),
  X (chdir), X (chmod), X (chown), X (chroot), X (clock_getres), X (clock_gettime), X (close), X (closedir),
  X (connect), X (dup), X (dup2), X (execve), X (faccessat), X (fchdir), X (fchmod), X (fchmodat), X (fchown),
  X (fchownat), V (fcntl), X (fdopendir), X (flock), X (fork), X (fstat), X (fstatat), X (fsync), X (ftruncate),
  X (futimens), X (getcwd), X (getegid), X (geteuid), X (getgid), X (getgroups), X (getitimer), X (getpeername),
  X (getpgid), X (getpgrp), X (getpid), X (getppid), X (getpriority), X (getrlimit), X (getrusage), X (getsid),
  X (getsockname), X (getsockopt), X (gettimeofday), X (getuid), X (grantpt), V (ioctl), X (kill), X (lchown),
  X (linkat), X (listen), X (lseek), X (lstat), X (memset), X (mkdir), X (mkdirat), X (mmap), X (mprotect),
  X (munmap), X (nanosleep), V (openat), X (pipe), X (poll), X (pread), X (proc_pid_rusage), X (proc_pidinfo), X (proc_pidpath), X (pthread_attr_destroy),
  X (pthread_attr_init), X (pthread_attr_setdetachstate), X (pthread_attr_setstack), X (pthread_create),
  X (pthread_jit_write_protect_np), X (pthread_kill), X (pthread_self), X (pthread_sigmask),
  X (pthread_threadid_np), X (ptsname), X (pwrite), X (read), X (readdir), X (readlink), X (readlinkat), X (readv),
  X (realpath), X (recvfrom), X (rename), X (renameat), X (renameatx_np), X (rewinddir), X (rmdir),
  X (sched_yield), X (select), X (sendto), X (setgid), X (setitimer), X (setpgid), X (setpriority), X (setrlimit),
  X (setsid), X (setsockopt), X (setuid), X (shutdown), X (sigaction), X (sigpending), X (sigsuspend), X (socket),
  X (socketpair), X (stat), X (symlink), X (symlinkat), X (sync), X (sysctl), X (sysctlbyname), X (sys_icache_invalidate), X (tcdrain),
  X (tcflush), X (tcgetattr), X (tcgetsid), X (tcsendbreak), X (tcsetattr), X (truncate), X (umask), X (uname),
  X (unlink), X (unlinkat), X (unlockpt), X (utimensat), X (utimes), X (wait4), X (write), X (writev) };

static int trace_calls;
static const char *coverage;

/* Every import goes through a small stub that names it: X16 = its index.  */
void *
enter_import (u64 index, const u64 *args)
{
  struct import *i = &imports[index];
  i->called = 1;
  if (trace_calls)
    {
      char line[200];
      int n = snprintf (line, sizeof line, "[%d] %s (%lx, %lx, %lx, %lx, %lx, %lx)\n", getpid (), i->name + 1,
			(long) args[0], (long) args[1], (long) args[2], (long) args[3], (long) args[4], (long) args[5]);
      if (write (2, line, (size_t) n) < 0) return i->function;
    }
  return i->function;
}
void import_common (void);
__asm__ (".text\n.globl import_common\nimport_common:\n"
	 " sub sp, sp, #96\n stp x0, x1, [sp]\n stp x2, x3, [sp, #16]\n stp x4, x5, [sp, #32]\n"
	 " stp x6, x7, [sp, #48]\n stp x29, x30, [sp, #64]\n mov x0, x16\n mov x1, sp\n bl enter_import\n mov x16, x0\n"
	 " ldp x0, x1, [sp]\n ldp x2, x3, [sp, #16]\n ldp x4, x5, [sp, #32]\n ldp x6, x7, [sp, #48]\n"
	 " ldp x29, x30, [sp, #64]\n add sp, sp, #96\n br x16\n");

static void
write_coverage (void)
{
  if (!coverage) return;
  FILE *f = fopen (coverage, "a");
  if (!f) return;
  for (size_t i = 0; i < COUNT (imports); i++)
    if (imports[i].called) fprintf (f, "%s\n", imports[i].name + 1);
  fclose (f);
}
static void x__exit (int c) { write_coverage (); _exit (c); }

static u32 *stubs;
static u64
import_address (const char *name)
{
  for (size_t i = 0; i < COUNT (imports); i++)
    if (!strcmp (imports[i].name, name)) return (u64) (stubs + 6 * i);
  die ("no such function in this libSystem: %s", name);
}
static void
make_stubs (void)
{
  size_t n = COUNT (imports) * 24;
  stubs = mmap (0, n, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
  for (size_t i = 0; i < COUNT (imports); i++)
    {
      u32 *s = stubs + 6 * i; u64 to = (u64) import_common;
      s[0] = 0xd2800010 | (u32) i << 5;		/* mov x16, i */
      s[1] = 0x58000071;			/* ldr x17, .+12 */
      s[2] = 0xd61f0220;			/* br x17 */
      s[3] = 0xd503201f; memcpy (s + 4, &to, 8);
    }
  mprotect (stubs, n, PROT_READ | PROT_EXEC);
  __builtin___clear_cache ((char *) stubs, (char *) stubs + n);
}

/* ---- Mach-O ---- */

static u8 *file; static size_t file_size;
static u32 rd32 (u64 o) { u32 v; if (o + 4 > file_size) die ("truncated file"); memcpy (&v, file + o, 4); return v; }
static u64 rd64 (u64 o) { u64 v; if (o + 8 > file_size) die ("truncated file"); memcpy (&v, file + o, 8); return v; }
static u32 be32 (u64 o) { return __builtin_bswap32 (rd32 (o)); }

static void
sha256 (const u8 *p, size_t n, u8 *out)
{
  static const u32 k[64] = {
    0x428a2f98,0x71374491,0xb5c0fbcf,0xe9b5dba5,0x3956c25b,0x59f111f1,0x923f82a4,0xab1c5ed5,
    0xd807aa98,0x12835b01,0x243185be,0x550c7dc3,0x72be5d74,0x80deb1fe,0x9bdc06a7,0xc19bf174,
    0xe49b69c1,0xefbe4786,0x0fc19dc6,0x240ca1cc,0x2de92c6f,0x4a7484aa,0x5cb0a9dc,0x76f988da,
    0x983e5152,0xa831c66d,0xb00327c8,0xbf597fc7,0xc6e00bf3,0xd5a79147,0x06ca6351,0x14292967,
    0x27b70a85,0x2e1b2138,0x4d2c6dfc,0x53380d13,0x650a7354,0x766a0abb,0x81c2c92e,0x92722c85,
    0xa2bfe8a1,0xa81a664b,0xc24b8b70,0xc76c51a3,0xd192e819,0xd6990624,0xf40e3585,0x106aa070,
    0x19a4c116,0x1e376c08,0x2748774c,0x34b0bcb5,0x391c0cb3,0x4ed8aa4a,0x5b9cca4f,0x682e6ff3,
    0x748f82ee,0x78a5636f,0x84c87814,0x8cc70208,0x90befffa,0xa4506ceb,0xbef9a3f7,0xc67178f2 };
  u32 h[8] = { 0x6a09e667,0xbb67ae85,0x3c6ef372,0xa54ff53a,0x510e527f,0x9b05688c,0x1f83d9ab,0x5be0cd19 };
  size_t blocks = (n + 9 + 63) / 64;
  for (size_t b = 0; b < blocks; b++)
    {
      u8 m[64]; u32 w[64], s[8];
      for (size_t i = 0; i < 64; i++)
	{ size_t j = b * 64 + i; m[i] = j < n ? p[j] : j == n ? 0x80 : 0; }
      if (b == blocks - 1) for (int i = 0; i < 8; i++) m[63 - i] = (u8) ((u64) n * 8 >> (8 * i));
      for (int i = 0; i < 16; i++) w[i] = (u32) m[4*i] << 24 | m[4*i+1] << 16 | m[4*i+2] << 8 | m[4*i+3];
#define R(x, c) ((x) >> (c) | (x) << (32 - (c)))
      for (int i = 16; i < 64; i++)
	w[i] = w[i-16] + (R (w[i-15], 7) ^ R (w[i-15], 18) ^ w[i-15] >> 3) + w[i-7] + (R (w[i-2], 17) ^ R (w[i-2], 19) ^ w[i-2] >> 10);
      memcpy (s, h, 32);
      for (int i = 0; i < 64; i++)
	{
	  u32 t1 = s[7] + (R (s[4], 6) ^ R (s[4], 11) ^ R (s[4], 25)) + ((s[4] & s[5]) ^ (~s[4] & s[6])) + k[i] + w[i];
	  u32 t2 = (R (s[0], 2) ^ R (s[0], 13) ^ R (s[0], 22)) + ((s[0] & s[1]) ^ (s[0] & s[2]) ^ (s[1] & s[2]));
	  memmove (s + 1, s, 28); s[4] += t1; s[0] = t1 + t2;
	}
      for (int i = 0; i < 8; i++) h[i] += s[i];
    }
  for (int i = 0; i < 32; i++) out[i] = (u8) (h[i / 4] >> (24 - 8 * (i % 4)));
}

static void
check_signature (u64 off, u64 size)
{
  if (off + size != file_size) die ("the signature does not end the file");
  if (be32 (off) != 0xfade0cc0) die ("no embedded signature");
  for (u32 i = 0; i < be32 (off + 8); i++)
    {
      if (be32 (off + 12 + 8 * i) != 0) continue;
      u64 cd = off + be32 (off + 16 + 8 * i);
      if (be32 (cd) != 0xfade0c02) die ("no code directory");
      u32 hashes = be32 (cd + 16), slots = be32 (cd + 28), limit = be32 (cd + 32);
      u8 bytes = file[cd + 36], type = file[cd + 37], shift = file[cd + 39];
      if (!(be32 (cd + 12) & 2)) die ("the signature is not ad hoc");
      if (type != 2 || bytes != 32) die ("signature: hash type %d", type);
      if (limit != off) die ("the signature covers %u of %lu bytes", limit, (long) off);
      if (slots != (limit + (1u << shift) - 1) >> shift) die ("signature: %u slots", slots);
      for (u32 s = 0; s < slots; s++)
	{
	  u8 h[32]; u64 at_ = (u64) s << shift, n = limit - at_ < 1u << shift ? limit - at_ : 1u << shift;
	  sha256 (file + at_, n, h);
	  if (memcmp (h, file + cd + hashes + 32ul * s, 32)) die ("signature: page %u was changed", s);
	}
      return;
    }
  die ("signature without a code directory");
}

struct segment { char name[17]; u64 vm, vmsize, off, size; int prot; u32 flags; } segments[16];
static int nsegments;

static void
fix_pages (u64 fix)
{
  u64 starts = fix + rd32 (fix + 4), table = fix + rd32 (fix + 8), names = fix + rd32 (fix + 12);
  if (rd32 (fix + 20) != 1) die ("fixups: import format %u", rd32 (fix + 20));
  for (u32 s = 0; s < rd32 (starts); s++)
    {
      u32 o = rd32 (starts + 4 + 4 * s);
      if (!o) continue;
      u64 info = starts + o, seg = rd64 (info + 8);
      u32 page = rd32 (info + 4) & 0xffff, format = rd32 (info + 4) >> 16, count = rd32 (info + 20) & 0xffff;
      if (page != PAGE || (format != 2 && format != 6)) die ("fixups: page %u format %u", page, format);
      for (u32 p = 0; p < count; p++)
	{
	  u16 start; memcpy (&start, file + info + 22 + 2 * p, 2);
	  if (start == 0xffff) continue;
	  for (u64 where = image_base + image_slide + seg + p * PAGE + start;;)
	    {
	      u64 v = *(u64 *) where, next = v >> 51 & 0xfff;
	      if (v >> 63)
		{
		  u32 entry = rd32 (table + 4 * (v & 0xffffff));
		  if ((entry & 0xff) != 1) die ("fixups: library ordinal %u", entry & 0xff);
		  *(u64 *) where = import_address ((char *) file + names + (entry >> 9)) + (v >> 24 & 0xff);
		}
	      else
		*(u64 *) where = (v & 0xfffffffff) + (v >> 36 & 0xff) * (1ul << 56)
				 + image_slide + (format == 6 ? image_base : 0);
	      if (!next) break;
	      where += 4 * next;
	    }
	}
    }
}

static u64
load (const char *path)
{
  int fd = open (path, O_RDONLY); struct stat s;
  if (fd < 0 || fstat (fd, &s)) die ("%s: %s", path, strerror (errno));
  file_size = (size_t) s.st_size;
  file = mmap (0, file_size, PROT_READ, MAP_PRIVATE, fd, 0);
  if (rd32 (0) != 0xfeedfacf || rd32 (4) != 0x100000c || rd32 (12) != 2) die ("not an arm64 Mach-O program");
  if ((rd32 (24) & 0x200084) != 0x200084) die ("flags %#x: want PIE, TWOLEVEL, DYLDLINK", rd32 (24));
  u64 fix = 0, entry = 0, signature = 0, o = 32; int system = 0, dyld = 0;
  for (u32 i = 0; i < rd32 (16); i++)
    {
      u32 cmd = rd32 (o), size = rd32 (o + 4);
      if (size % 8) die ("load command %u has size %u", i, size);
      if (cmd == 0x19)
	{
	  struct segment *g = &segments[nsegments++];
	  memcpy (g->name, file + o + 8, 16);
	  g->vm = rd64 (o + 24); g->vmsize = rd64 (o + 32); g->off = rd64 (o + 40); g->size = rd64 (o + 48);
	  g->prot = (int) rd32 (o + 60); g->flags = rd32 (o + 68);
	  if (g->vm % PAGE || g->off % PAGE) die ("%s is not aligned to 16 KiB", g->name);
	  if (g->off + g->size > file_size || g->size > g->vmsize) die ("%s is truncated", g->name);
	  if ((g->prot & 6) == 6) die ("%s is writable and executable", g->name);
	  if (!strcmp (g->name, "__TEXT")) image_base = g->vm;
	  if (g->vm + g->vmsize > image_end) image_end = g->vm + g->vmsize;
	}
      else if (cmd == 0x80000028) entry = rd64 (o + 8);
      else if (cmd == 0x80000034) fix = rd32 (o + 8);
      else if (cmd == 0x1d) signature = rd32 (o + 8), check_signature (signature, rd32 (o + 12));
      else if (cmd == 0xe) dyld = !strcmp ((char *) file + o + rd32 (o + 8), "/usr/lib/dyld");
      else if (cmd == 0xc)
	{
	  if (strcmp ((char *) file + o + rd32 (o + 8), "/usr/lib/libSystem.B.dylib"))
	    die ("no such library: %s", (char *) file + o + rd32 (o + 8));
	  system = 1;
	}
      o += size;
    }
  if (!signature) die ("killed: the program is not signed");
  if (!system || !dyld || !entry || !fix) die ("a load command is missing");
  u8 *room = mmap (0, image_end - image_base + PAGE, PROT_NONE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
  image_slide = (((u64) room + PAGE - 1) & ~(PAGE - 1)) - image_base;
  for (int i = 0; i < nsegments; i++)
    {
      struct segment *g = &segments[i];
      if (!g->prot) continue;
      void *to = (void *) (g->vm + image_slide);
      mprotect (to, g->vmsize, PROT_READ | PROT_WRITE);
      memcpy (to, file + g->off, g->size);
      if (g->prot & 4)
	for (u64 c = 0; c + 4 <= g->size; c += 4)
	  if ((*(u32 *) ((u8 *) to + c) & 0xffe0001f) == 0xd4000001 && c >= rd32 (20))
	    die ("raw system call at %#lx", (long) (g->vm + c));
    }
  fix_pages (fix);
  for (int i = 0; i < nsegments; i++)
    if (segments[i].prot)
      mprotect ((void *) (segments[i].vm + image_slide), segments[i].vmsize,
		segments[i].flags & 0x10 ? PROT_READ : segments[i].prot);
  __builtin___clear_cache ((char *) image_base + image_slide, (char *) image_end + image_slide);
  close (fd);
  return image_base + image_slide + entry;
}

static void
crash (int l, siginfo_t *info, void *context)
{
  ucontext_t *u = context;
  char line[900];
  u64 pc = u->uc_mcontext.pc, lr = u->uc_mcontext.regs[30];
  int n = snprintf (line, sizeof line, "macho-run: signal %d at pc %#lx (file address %#lx) lr %#lx (%#lx) data %p sp %#lx\n",
		    l, (long) pc, (long) (pc - image_slide), (long) lr, (long) (lr - image_slide), info->si_addr,
		    (long) u->uc_mcontext.sp);
  for (int i = 0; i < 29; i++)
    n += snprintf (line + n, sizeof line - (size_t) n, " x%d=%lx", i, (long) u->uc_mcontext.regs[i]);
  line[n++] = '\n';
  if (write (2, line, (size_t) n) < 0) _exit (98);
  _exit (128 + l);
}

int
main (int argc, char **argv, char **envp)
{
  char *name = 0;
  self = realpath (argv[0], 0);
  if (argc > 3 && !strcmp (argv[1], "-a")) { name = argv[2]; argv += 2; argc -= 2; }
  if (argc < 2) die ("usage: macho-run PROGRAM ARGUMENT...");
  if (!self) self = argv[0];
  trace_calls = getenv ("MACHO_RUN_TRACE") != 0;
  coverage = getenv ("MACHO_RUN_COVERAGE");
  if (!realpath (argv[1], program)) die ("%s: %s", argv[1], strerror (errno));
  make_stubs ();
  int (*entry) (int, char **, char **, char **) = (void *) load (program);
  static char alternate[65536];
  stack_t stack = { .ss_sp = alternate, .ss_size = sizeof alternate };
  sigaltstack (&stack, 0);
  struct sigaction a = { .sa_sigaction = crash, .sa_flags = SA_SIGINFO | SA_ONSTACK };
  int fatal[] = { SIGSEGV, SIGBUS, SIGILL, SIGTRAP };
  for (size_t i = 0; i < COUNT (fatal); i++) sigaction (fatal[i], &a, 0);
  if (name) argv[1] = name;
  x__exit (entry (argc - 1, argv + 1, envp, envp));
}
