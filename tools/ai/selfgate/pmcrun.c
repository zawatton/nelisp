/* Count user instructions of COMMAND and its descendants (Linux perf).
 * Built on demand by pmc-ir.sh; no dependency on perf or Valgrind headers.
 * SELFGATE_PMC_WINDOW leaves the event disabled until the child enables it
 * through the descriptor transferred with SCM_RIGHTS. The zero control counts
 * only enable/disable overhead. SELFGATE_PMC_PARENT_ONLY excludes exec children
 * for rows whose old Callgrind scope was parent-only.
 */
#define _GNU_SOURCE
#include <linux/perf_event.h>
#include <sys/syscall.h>
#include <sys/wait.h>
#include <sys/socket.h>
#include <stdlib.h>
#include <unistd.h>
#include <errno.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

int main(int argc, char **argv) {
  if (argc < 2) return 2;
  int gate[2];
  if (socketpair(AF_UNIX, SOCK_STREAM, 0, gate)) { perror("socketpair"); return 2; }
  pid_t child = fork();
  if (child < 0) { perror("fork"); return 2; }
  if (!child) {
    close(gate[1]);
    char token, ancillary[CMSG_SPACE(sizeof(int))];
    struct iovec io = { &token, 1 };
    struct msghdr msg = {0};
    msg.msg_iov = &io; msg.msg_iovlen = 1;
    msg.msg_control = ancillary; msg.msg_controllen = sizeof ancillary;
    if (recvmsg(gate[0], &msg, 0) != 1) _exit(126);
    struct cmsghdr *cmsg = CMSG_FIRSTHDR(&msg);
    if (!cmsg || cmsg->cmsg_level != SOL_SOCKET || cmsg->cmsg_type != SCM_RIGHTS)
      _exit(126);
    int counter;
    memcpy(&counter, CMSG_DATA(cmsg), sizeof counter);
    close(gate[0]);
    if (getenv("SELFGATE_PMC_WINDOW")) {
      char number[32];
      snprintf(number, sizeof number, "%d", counter);
      if (setenv("SELFGATE_PMC_FD", number, 1)) _exit(126);
    } else {
      /* Ordinary rows need neither the descriptor nor an extra Lisp getenv
       * entry. Match pmcrun2's child environment and file-descriptor layout. */
      close(counter);
      unsetenv("SELFGATE_PMC_FD");
    }
    unsetenv("SELFGATE_PMC_PARENT_ONLY");
    unsetenv("SELFGATE_IR_BACKEND");
    execvp(argv[1], argv + 1);
    perror("execvp");
    _exit(127);
  }
  close(gate[0]);
  struct perf_event_attr attr;
  memset(&attr, 0, sizeof attr);
  attr.size = sizeof attr;
  attr.type = PERF_TYPE_HARDWARE;
  attr.config = PERF_COUNT_HW_INSTRUCTIONS;
  attr.disabled = 1;
  attr.enable_on_exec = !getenv("SELFGATE_PMC_WINDOW");
  attr.inherit = !getenv("SELFGATE_PMC_PARENT_ONLY");
  attr.exclude_kernel = 1;
  attr.exclude_hv = 1;
  attr.read_format = PERF_FORMAT_TOTAL_TIME_ENABLED | PERF_FORMAT_TOTAL_TIME_RUNNING;
  int fd = syscall(SYS_perf_event_open, &attr, child, -1, -1, 0);
  if (fd < 0) {
    perror("perf_event_open instructions");
    kill(child, SIGKILL);
    close(gate[1]);
    waitpid(child, NULL, 0);
    return 2;
  }
  char token = 'x', ancillary[CMSG_SPACE(sizeof(int))];
  struct iovec io = { &token, 1 };
  struct msghdr msg = {0};
  memset(ancillary, 0, sizeof ancillary);
  msg.msg_iov = &io; msg.msg_iovlen = 1;
  msg.msg_control = ancillary; msg.msg_controllen = sizeof ancillary;
  struct cmsghdr *cmsg = CMSG_FIRSTHDR(&msg);
  cmsg->cmsg_level = SOL_SOCKET; cmsg->cmsg_type = SCM_RIGHTS;
  cmsg->cmsg_len = CMSG_LEN(sizeof(int));
  memcpy(CMSG_DATA(cmsg), &fd, sizeof fd);
  if (sendmsg(gate[1], &msg, 0) != 1) { perror("gate"); kill(child, SIGKILL); }
  close(gate[1]);
  int status;
  while (waitpid(child, &status, 0) < 0) {
    if (errno != EINTR) { perror("waitpid"); return 2; }
  }
  uint64_t counts[3];
  if (read(fd, counts, sizeof counts) != sizeof counts) { perror("read perf"); return 2; }
  close(fd);
  int rc = WIFEXITED(status) ? WEXITSTATUS(status) : 128 + WTERMSIG(status);
  /* Never silently accept a multiplexed or unscheduled measurement. */
  if (!counts[0] || !counts[1] || counts[1] != counts[2]) {
    fprintf(stderr, "instructions not continuously scheduled\n");
    return 2;
  }
  fprintf(stderr, "instr=%llu rc=%d\n", (unsigned long long)counts[0], rc);
  return rc;
}
