# Everyday operations census on r109

## Method

NeLisp was built from `3ee2ef7d22d712ce6f871c8da3f057ae55472fe8` and cold-loaded from its batch runtime dump. The oracle was GNU Emacs 31.1 with `-Q --batch` on an Intel Xeon Platinum 8573C cloud host. The local NeLisp reader SHA-256 was `2ad14c51966838b2eb45e6686f5e6452dfd467963fddf8eea3320cb86a44afea` and the batch dump SHA-256 was `b763043c31643f34e0a8984b6b5b1d9aef06ae45b918eb95c87a78c066c521f4`. The probes generate all workload data locally, use a fresh editor process, home, working directory, and temporary directory for every sample, and alternate NeLisp and GNU on CPU 3 for the main comparison. File fixtures are warm in the OS page cache after generation. Startup, fixture setup, and result verification are outside the measured intervals. The probes bind `large-file-warning-threshold` to nil and keep the usual mode setup. The backup fixture enables backups for its temporary file. Recovery answers “yes” without waiting for a person.

The first-save and auto-save checks compare every written byte against the fixture. First-save checks also use the original inode to distinguish rename and copy. The filter and recovery rows compare byte length or character count and a SHA-256 digest. RPC checks all 200 replies, including the Unicode URI and request-specific position. The VC callback checks the 20 edited paths against the fixture. Stream timing runs from process creation through the last append. Git status timing runs through the final status callback. Each IME row checks the resulting 500 kana and reports the median and nearest-rank p99 of the individual samples. Quail uses `command-execute` with the `japanese` input method and supplies a synthetic Return to accept each conversion. DDSKK uses the key’s normal `skk-insert` binding. Both use Org Font Lock with explicit dirty-line fontification to exercise it in batch.

Wall-time probes use separate runs with targeted advice. Their totals are inclusive and can overlap. A separate `strace` run counts successful Git execs. The coordinator’s write-region premise was 9.10 ms on NeLisp and 8.87 ms on GNU (1.03×) on the r109 pin. That premise is a direct write measurement.

## Results

Times are milliseconds. Each cell shows the median and range across three alternating runs. The ASCII RPC control ran on CPU 1. Attribution used separate instrumented runs. Ratios require a completed workload with a matching result. The copy-backup time on NeLisp covers the save attempt that omitted the backup.

| Workload | NeLisp | GNU 31.1 | NL/GNU | Dominant cost or parity evidence |
| --- | ---: | ---: | ---: | --- |
| Open 20 MiB of mixed UTF-8 | 1,813 (1,786–2,205) | 529 (459–892) | 3.43× | `after-find-file` took 912 of 1,354 ms in the attribution run. `normal-mode` accounted for 271 ms inside it. File insertion took 372 ms. Both opened in `text-mode`. `vendor/emacs-lisp/files.el:2895`, `packages/emacs-lib-core/src/files-standalone-buffer.el:805`. |
| Go to buffer end | 0.042 (0.031–0.099) | 0.00249 (0.00247–0.00262) | 16.87× | Timed `goto-char` at `point-max` after visiting. Both reached the same marker-relative position in the next phase. |
| Search backward about 128 KiB | 6.68 (1.21–7.65) | 1.48 (0.377–2.62) | 4.51× | The `search-backward` phase found the same unique marker and character position on both editors. |
| Open one 2 MiB line | 229 (198–1,230) | 39.5 (37.2–41.8) | 5.79× | `after-find-file` took 968 of 1,111 ms in the attribution run. File insertion took 59 ms. Both opened in `text-mode`. `vendor/emacs-lisp/files.el:2895`. |
| Move to end of the 2 MiB line | 1.01 (0.922–7.21) | 0.00288 (0.00273–0.00292) | 350.59× | The `end-of-line` call took 10.6 of 10.9 ms in the attribution run. Both landed immediately before the terminating newline. |
| Auto-save 20 modified 64 KiB buffers | 298 (234–313) | 130 (31.2–176) | 2.30× | Twenty `write-region` calls accounted for 168 of 253 ms in the attribution run. All 20 auto-save files matched and the visited files kept their original bytes. `packages/emacs-lib-core/src/emacs-cc-fileio-1.el:47`. |
| First save with rename backup, 1.25 MiB | 70.8 (70.2–94) | 276 (223–277) | 0.26× | `basic-save-buffer-2` accounted for 58 of 67 ms in the attribution run. `rename-file` took 1.5 ms. Both took the original inode into the backup. `vendor/emacs-lisp/files.el:6220`. |
| First save with copy backup, 1.25 MiB | 33.6 (29–72.1) | 182 (155–332) | — | The NeLisp save wrote the edited file. All three runs lacked the backup. `backup-buffer-copy` passed KEEP-TIME to `copy-file`, which signaled before writing a backup. `vendor/emacs-lisp/files.el:5453`, `scripts/nelisp-stdlib-prelude.el:26339`. |
| Filter appends 50 MiB in 4 KiB lines | 20,756 (17,989–28,638) | 1,235 (1,159–2,367) | 16.81× | The native drain loop accounted for 25.6 of 25.9 s with advice. The appending callback accounted for 14.5 s inside it. NeLisp made 12,800 filter calls and GNU made 800 in every timed run. Both produced the same SHA-256. `packages/emacs-lib-core/src/emacs-process.el:416`. |
| JSON-RPC, 200 requests, ASCII URI | 12,118 (12,010–13,529) | 354 (241–777) | 34.20× | The synchronous pump accounted for 6.74 of 8.48 s with advice. The filter accounted for 3.95 s inside it, with 200 receive calls and all replies checked. `vendor/emacs-lisp/jsonrpc.el:433`, `vendor/emacs-lisp/jsonrpc.el:790`. |
| JSON-RPC, Unicode URI | — | 181 (105–306) | — | All three NeLisp runs timed out on request 1 after 5 s. The pipe trace showed a complete 122-byte body. The binary process buffer reported 116 bytes available after the header. Each of the three Japanese characters occupies three bytes on the wire and one position in the buffer. The drain loop calls `nelisp-process-read-output` without RAW, so the native reader creates a multibyte string. JSON parsing and reply dispatch each ran zero times. `vendor/emacs-lisp/jsonrpc.el:828`, `packages/emacs-lib-core/src/emacs-process.el:416`, `scripts/nelisp-standalone-build.el:48742`. |
| Quail Japanese, median key | — | 0.595 (0.319–0.634) | — | The bare dump lacked the standard Japanese registration. Loading the stock `leim-list` reached Quail conversion. The first key then failed in the command loop with `wrong-type-argument (listp 97)`. An isolated `(no-record . 97)` unread event produced the same error on NeLisp and returned `a` on GNU. `vendor/emacs-lisp/international/quail.el:1375`, `packages/emacs-lib-core/src/emacs-command-loop.el:2811`. |
| Quail Japanese, p99 key | — | 3.57 (3.39–7.34) | — | GNU checked all 500 kana each run. The NeLisp sequence stopped on its first key. |
| DDSKK in Org, median key | 37.8 (32.9–72.3) | 0.2 (0.193–0.207) | 189.06× | `skk-insert` accumulated 36.9 s over 500 calls with advice. `font-lock-ensure` accumulated 28.7 s, including 28.5 s in `jit-lock-fontify-now`. Both engines checked all 500 kana. DDSKK `skk.el:994`, `vendor/emacs-lisp/jit-lock.el:418`. |
| DDSKK in Org, p99 key | 150 (144–328) | 3.6 (3.24–5.24) | 41.62× | Nearest-rank p99 over 500 samples per process. |
| Git directory status, 2,000 files and 20 edited | 1,233 (970–1,307) | 99.1 (96.1–99.2) | 12.44× | Two traced successes counted six Git execs per editor. Five asynchronous stages and the initial synchronous call identified the same 20 edited paths. In a successful NeLisp attribution run, the pump accumulated 574 ms and the five status stage callbacks accumulated 259 ms. One of three uninstrumented repeat runs and one attribution run also hit `Unexpected process state` in the dispatcher. `vendor/emacs-lisp/vc/vc-git.el:725`, `vendor/emacs-lisp/vc/vc-dispatcher.el:233`. |
| Recover 1.25 MiB of auto-save data | — | 244 (232–384) | — | All three NeLisp runs failed when the confirmation window closed. A same-window diagnostic reached the second file read and failed with `coding-system-error (auto-save-coding)`. GNU recovered the expected SHA-256 into a modified buffer and preserved the original disk file. `vendor/emacs-lisp/window.el:4199`, `vendor/emacs-lisp/files.el:7459`. |

Throughput was **2.53 MB/s** on NeLisp and **42.46 MB/s** on GNU. The largest callback gaps across the three streams were **1,939 ms** and **217 ms**, respectively. MB/s uses decimal megabytes and the input is 50 MiB. A second instrumented NeLisp stream recorded one collection over 12,800 filter calls.

The DDSKK p99 exceeded the 50 ms typing budget in every NeLisp run. The median large-file opens, auto-save cycle, and Git status exceeded 100 ms. The ASCII RPC control averaged 60.6 ms per completed request in the median NeLisp batch and 1.77 ms on GNU. The second three-pair I/O block on CPU 2 reproduced the slow opens at 1,484 and 617 ms on NeLisp, the faster rename backup at 76 ms, and the missing copy backup. Wall times varied across the shared host.

## Daily impact

The score is the measured ratio times an illustrative frequency for a Japanese editing and LSP workday. The measured motions stayed below the 50 ms budget. The four failing variants have no comparable ratio and remain correctness blockers.

| Rank | Operation | Assumed operations/day | NL/GNU | Score |
| ---: | --- | ---: | ---: | ---: |
| 1 | DDSKK key with Org Font Lock | 500 | 189.06× | 94,528.0 |
| 2 | LSP request, ASCII control | 200 | 34.20× | 6,839.7 |
| 3 | Git directory status | 10 | 12.44× | 124.4 |
| 4 | Auto-save cycle | 20 | 2.30× | 46.0 |
| 5 | Process stream | 2 | 16.81× | 33.6 |
| 6 | Open a 20 MiB file | 2 | 3.43× | 6.9 |
| 7 | Open a file with a 2 MiB line | 1 | 5.79× | 5.8 |
| 8 | First save with rename backup | 4 | 0.26× | 1.0 |

| Follow-up lane | Proposed rows and acceptance |
| --- | --- |
| `cloud/ime-key-latency1` | `ime-org-skk-key` for 500 checked kana with Org Font Lock, with a 50 ms p99 goal. Add `par-quail-japanese-key` and a focused unread-event golden for `(no-record . 97)`. Attribute the SKK insert and dirty-line fontification separately. |
| `cloud/jsonrpc-roundtrip1` | `jsonrpc-hover-200` with the subprocess and 200 checked replies. Track per-request latency and the 100 ms command cap. Add a Unicode Content-Length golden with split frames, including the 122-byte reply that stalls on r109. Focus on binary transport and filter dispatch. |
| `cloud/vc-git-status1` | `vc-git-status-2k` for the 20 edited paths, elapsed time, and six-exec baseline. Add a rapid-exit sentinel golden and check both clean and edited repositories. Focus on Git dispatch and completion. |

Any fast path in these lanes needs GNU-golden rows for function redefinition and buffer-local state, plus a control that fails when its invalidation is disabled. For IME use the active input method and Font Lock settings. For RPC use the connection's process filter and coding. For VC use the repository buffer's `default-directory` and process completion hooks.

## Reproduce

Build the standalone reader and bake the runtime dump with GNU Emacs 31.1 on PATH. Then run these commands from the r109 workspace.

```sh
python3 bench/census/everyday-ops2/run.py --gnu /path/to/emacs-31.1 \
  --runs 3 --cpu 3 --out /tmp/eo2-timings
python3 bench/census/everyday-ops2/run.py --gnu /path/to/emacs-31.1 \
  --runs 1 --cpu 3 --profile --out /tmp/eo2-probes
python3 bench/census/everyday-ops2/run.py --gnu /path/to/emacs-31.1 \
  --runs 1 --cpu 3 --trace-vc --out /tmp/eo2-vc-trace vc
python3 bench/census/everyday-ops2/run.py --gnu /path/to/emacs-31.1 \
  --runs 3 --cpu 1 --out /tmp/eo2-ascii-timings rpc-ascii
python3 bench/census/everyday-ops2/run.py --gnu /path/to/emacs-31.1 \
  --runs 1 --cpu 3 --profile --trace-rpc --out /tmp/eo2-blockers \
  rpc quail-unread recover-same-window
```

To include SKK, pass `--skk-path` pointing to a shared DDSKK Lisp directory. This census uses Debian DDSKK `17.1+0.20221030-2` staged to UTF-8 with `tools/ai/tree-eval/stage-ddskk.el`. The driver retains stdout and stderr for each process, metrics and key samples in `summary.json`, and traces when enabled. It finishes the selected comparisons and exits 1 if any result fails parity.
