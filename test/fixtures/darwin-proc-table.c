/* Offsets that emacs-darwin-info.el reads, printed from Apple's headers:
     clang -target arm64-apple-macos12 -fno-integrated-as -isystem $NELISP_DARWIN_HEADERS -S -o - darwin-proc-table.c
   Each "@ABI NAME VALUE" line of the output is a row. */
#include <stddef.h>
#include <sys/types.h>
#include <sys/sysctl.h>
#include <sys/proc.h>
#include <sys/proc_info.h>
#include <sys/resource.h>
#define V(name, value) __asm__ volatile ("\n@ABI " name " %c0" :: "n" ((long long) (value)))
#define O(tag, type, member) V (tag, offsetof (type, member))
void rows (void)
{
  V ("kinfo.size", sizeof (struct kinfo_proc));
  O ("kinfo.start-sec", struct kinfo_proc, kp_proc.p_un.__p_starttime.tv_sec);
  O ("kinfo.start-usec", struct kinfo_proc, kp_proc.p_un.__p_starttime.tv_usec);
  O ("kinfo.stat", struct kinfo_proc, kp_proc.p_stat);
  O ("kinfo.pid", struct kinfo_proc, kp_proc.p_pid);
  O ("kinfo.nice", struct kinfo_proc, kp_proc.p_nice);
  O ("kinfo.comm", struct kinfo_proc, kp_proc.p_comm);
  O ("kinfo.uid", struct kinfo_proc, kp_eproc.e_ucred.cr_uid);
  O ("kinfo.svgid", struct kinfo_proc, kp_eproc.e_pcred.p_svgid);
  O ("kinfo.ppid", struct kinfo_proc, kp_eproc.e_ppid);
  O ("kinfo.pgid", struct kinfo_proc, kp_eproc.e_pgid);
  O ("kinfo.tpgid", struct kinfo_proc, kp_eproc.e_tpgid);
  O ("kinfo.tdev", struct kinfo_proc, kp_eproc.e_tdev);
  O ("rusage.user", struct rusage_info_v0, ri_user_time);
  O ("rusage.system", struct rusage_info_v0, ri_system_time);
  O ("rusage.pageins", struct rusage_info_v0, ri_pageins);
  V ("rusage.size", sizeof (struct rusage_info_v0));
  V ("taskinfo.size", sizeof (struct proc_taskinfo));
  O ("taskinfo.vsize", struct proc_taskinfo, pti_virtual_size);
  O ("taskinfo.rss", struct proc_taskinfo, pti_resident_size);
  O ("taskinfo.threadnum", struct proc_taskinfo, pti_threadnum);
  V ("CTL_KERN", CTL_KERN);
  V ("KERN_PROC", KERN_PROC);
  V ("KERN_PROC_ALL", KERN_PROC_ALL);
  V ("KERN_PROC_PID", KERN_PROC_PID);
  V ("KERN_PROCARGS2", KERN_PROCARGS2);
  V ("PROC_PIDTASKINFO", PROC_PIDTASKINFO);
  V ("loadavg.size", sizeof (struct loadavg));
  O ("loadavg.fscale", struct loadavg, fscale);
  V ("xsw.size", sizeof (struct xsw_usage));
  O ("xsw.total", struct xsw_usage, xsu_total);
  O ("xsw.avail", struct xsw_usage, xsu_avail);
}
