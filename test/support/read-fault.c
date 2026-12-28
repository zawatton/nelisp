/* read-fault PATH NTH ERRNO PROGRAM [ARG...]
   Run PROGRAM under ptrace and make the NTH read(2) or pread(2) of PATH fail with ERRNO
   (that read is not performed).  copy_file_range and FICLONE answer ENOSYS,
   so that a copy goes through read(2).  Linux x86_64 and no mocks: the
   program under test gets the error from its system call.  Exit status: the
   program's, 99 when no read was failed. */
#include <errno.h>
#include <limits.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ptrace.h>
#include <sys/syscall.h>
#include <sys/user.h>
#include <sys/wait.h>
#include <unistd.h>

#define MAXT 256
static struct { pid_t pid; int inside; long forced; } tasks[MAXT];

static int slot(pid_t pid) {
  int i, free_slot = -1;
  for (i = 0; i < MAXT; i++) {
    if (tasks[i].pid == pid) return i;
    if (!tasks[i].pid && free_slot < 0) free_slot = i;
  }
  if (free_slot < 0) exit(98);
  tasks[free_slot].pid = pid;
  tasks[free_slot].inside = 0;
  tasks[free_slot].forced = 0;
  return free_slot;
}

static int reads_path(pid_t pid, int fd, const char *path) {
  char link[64], target[PATH_MAX];
  ssize_t n;
  snprintf(link, sizeof link, "/proc/%d/fd/%d", (int)pid, fd);
  n = readlink(link, target, sizeof target - 1);
  if (n < 0) return 0;
  target[n] = 0;
  return strcmp(target, path) == 0;
}

int main(int argc, char **argv) {
  char path[PATH_MAX];
  int nth, err, seen = 0, hit = 0, status, code = 97;
  pid_t child, pid;
  if (argc < 5 || !realpath(argv[1], path)) return 96;
  nth = atoi(argv[2]);
  err = atoi(argv[3]);
  child = fork();
  if (child == 0) {
    ptrace(PTRACE_TRACEME, 0, 0, 0);
    raise(SIGSTOP);
    execvp(argv[4], argv + 4);
    _exit(127);
  }
  waitpid(child, &status, 0);
  ptrace(PTRACE_SETOPTIONS, child, 0,
         PTRACE_O_TRACESYSGOOD | PTRACE_O_TRACECLONE | PTRACE_O_TRACEFORK |
         PTRACE_O_TRACEVFORK | PTRACE_O_EXITKILL);
  ptrace(PTRACE_SYSCALL, child, 0, 0);
  while ((pid = waitpid(-1, &status, __WALL)) > 0) {
    int sig = 0, i = slot(pid);
    if (WIFEXITED(status) || WIFSIGNALED(status)) {
      if (pid == child)
        code = WIFEXITED(status) ? WEXITSTATUS(status) : 128 + WTERMSIG(status);
      tasks[i].pid = 0;
      continue;
    }
    if (WSTOPSIG(status) == (SIGTRAP | 0x80)) {
      struct user_regs_struct r;
      ptrace(PTRACE_GETREGS, pid, 0, &r);
      if (!tasks[i].inside) {
        long fail = 0;
        if ((r.orig_rax == SYS_read || r.orig_rax == SYS_pread64) && reads_path(pid, (int)r.rdi, path) &&
            ++seen == nth) {
          fail = -err;
          hit = 1;
        } else if (r.orig_rax == SYS_copy_file_range ||
                   (r.orig_rax == SYS_ioctl && r.rsi == 0x40049409))
          fail = -ENOSYS;
        if (fail) {
          r.orig_rax = -1;
          ptrace(PTRACE_SETREGS, pid, 0, &r);
        }
        tasks[i].forced = fail;
      } else if (tasks[i].forced) {
        r.rax = tasks[i].forced;
        ptrace(PTRACE_SETREGS, pid, 0, &r);
      }
      tasks[i].inside = !tasks[i].inside;
    } else if (WSTOPSIG(status) != SIGTRAP && WSTOPSIG(status) != SIGSTOP)
      sig = WSTOPSIG(status);
    ptrace(PTRACE_SYSCALL, pid, 0, sig);
  }
  return hit ? code : 99;
}
