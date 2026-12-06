# Network follow-up on r58

The first receive commit recorded a 10 MB loopback GET in 170.6 ms into
a buffer and 191.7 ms through a filter. The owner’s GNU reference was
109 ms. After the native send and single-descriptor readiness changes,
five more requests took a median of 111.2 ms into a buffer and 86.2 ms
through a filter. The same run measured 21.6 ms and 87.4 ms on GNU 31.1.
All four rows received the full 10,000,045 bytes including the header.
The unmodified r58 filter received 3,299,373 bytes in the 30.1 s allowed
by the batch probe.

## Connect and small replies

Linux x86-64, with the same Python HTTP server on 127.0.0.1 and no proxy.
The separate CPU columns use process CPU time from before the operation
through validation and cleanup. They include kernel CPU and native
runtime work. The wall columns time only the named API call. Medians
exclude the first of eight samples. The NeLisp column uses the rebuilt
runtime dump.

| Operation | GNU wall | NeLisp wall | GNU operation CPU | NeLisp operation CPU |
|---|---:|---:|---:|---:|
| Plain `make-network-process` | 0.10 ms | 1.33 ms | 0.12 ms | 2.14 ms |
| `accept-process-output`, immediate HTTP reply | 0.34 ms | 0.38 ms | 0.19 ms | 3.58 ms |
| Reply after 23 ms | 23.54 ms | 31.57 ms | 0.29 ms | 5.18 ms |
| EOF after 23 ms | 23.60 ms | 32.21 ms | 0.30 ms | 4.35 ms |
| Quiet socket, 50 ms timeout | 52.20 ms | 50.58 ms | 0.29 ms | 13.98 ms |
| Plain `open-network-stream` | 0.10 ms | Integer service rejected | 0.12 ms | — |
| Small HTTP `url-retrieve-synchronously` | 53.49 ms | Same rejection | 1.25 ms | — |

In another batch the immediate-reply wait on NeLisp had a 10.5 ms median.
The ready-before-wait and arrived-during-wait cases differ by one sleep
slice. A traced delayed data reply and a traced EOF each interleaved
zero-time polls with a 10.14 ms `nanosleep`. They returned at readiness
plus polling delay, before the 50 ms deadline. The strict test for a
blocking readiness wake currently fails and is available via
`--require-blocking-poll`. The shared `emacs-process-wait-fds` requires
`dealloc-bytes`, which is unbound in the tested reader. The shared wait
remains owned by `cloud/timer-time1`.

`strace -c` sampled one NeLisp connect with 3 µs of `socket` kernel CPU
and 8 µs of `connect` kernel CPU. The corresponding Lisp call tree
spent its first invocation in `emacs-network-ffi--socket` (5.6 ms
inclusive), `emacs-network-ffi--connect-inet` (5.6 ms including 4.8 ms
in address parsing) and `emacs-network-ffi--set-nonblocking` (2.4 ms).
The send path spent 3.8 ms on its first process lookup and 0.12 ms in the
native-send wrapper. These are inclusive timings from a separate
instrumented source run. Dump-time compilation covers the FFI dispatch,
IPv4 parsing, socket setup and process lookup functions without
performing network I/O at bake time. Five fresh restored images had a
3.86 ms median first plain connect. A separate source-loaded experiment
reduced the first-connect median from 19.22 ms to 9.26 ms when the same
functions were compiled first.

The GNU plain nowait call returned in 0.018 ms at the median with status
`connect`. The first observed `open` was about 1.3 ms after the call,
with a 1 ms pumping interval. NeLisp’s event-registry constructor ignores
`:nowait` and returned `open` on every trial. The NeLisp stream wrapper
forwards the numeric service without an address family, and the receiver
validates the default family as a UNIX socket path. Both the direct
stream call and URL retrieval hit this argument error before a connect
syscall. GNU’s URL row was sensitive to when the tiny reply arrived
relative to its own wait interval.

## Send, allocation and TLS

A peer withheld reads for 150 ms and validated all 4 MiB sent by
`process-send-string`. The trace showed a short write of 3,932,160 bytes,
then `EAGAIN` and writable polls, then four writes of 65,536 bytes.
The companion deterministic test forces the short write to split UTF-8
inside a character. `nl-ffi-write-bytes-at` takes a byte offset and copies
unibyte bytes or internal UTF-8 via the existing raw-memory primitive.
It checks the allocation bounds before writing and appends no NUL.

In a traced 10 MB filter transfer after the single-descriptor poll
change, there were 205 zero-time polls and no 4 KiB scratch mappings
after connect. Before that change, each readiness check mapped and
unmapped a 4 KiB page. Filter strings own their bytes and can outlive
the callback. The multi-descriptor poll still allocates its fd array.
An isolated counting-filter call, measured against a loop with the call
removed, cost about 0.88 µs on NeLisp and 0.71 µs on GNU. This includes
the two counter updates and excludes event dispatch and I/O.

The GNU synchronous TLS setup took medians of 18.8 ms through
`make-network-process` and 21.5 ms through `open-network-stream`
against the self-signed local OpenSSL server. Direct instrumentation of
libgnutls in a separate GNU cohort put most `gnutls_handshake` call pairs
under 1 ms in total. GNU nowait returned in 0.11 ms through
`make-network-process` and 0.34 ms through `open-network-stream`.
The observed TLS-open times were 22.8 ms and 21.1 ms. NeLisp’s
process-level capability is now nil and the
loopback test checks package fallback. The public constructor accepted
TCP to the TLS port but provided no negotiated peer status.

The existing dynamic reader’s independent GnuTLS FFI probe negotiated
TLS 1.3 on the same server. The seven warm samples had a median of
1.90 ms total after TCP connect, 1.73 ms inside instrumented FFI calls,
and a 0.11 ms Lisp and instrumentation residual. Warm
`gnutls_handshake` alone took 1.68 ms at the median. This probe timed
around the external calls, so their time includes transport waits.
The process TLS backend is awaiting an owner decision.

## Batch server and verification

A persistent batch `server.el` accepted GNU 31.1 `emacsclient --eval`
over a private UNIX socket. Each sample started a fresh client and checked
the returned `42`. Medians over 25 samples were 1.13 ms for GNU and
11.91 ms for NeLisp. In a separate `strace -c -w` client sample,
receive syscalls took 0.66 ms against GNU and 7.31 ms against NeLisp.
The NeLisp server’s ten-request `strace -c` counted 0.30 ms of kernel
CPU in poll and 5.22 ms in total, including server startup.

The eight network comparison rows passed against GNU both in a
source-loaded batch probe and from the rebuilt runtime dump. Run the
source comparison with:

```sh
python3 -I test/emacs-lib/net-speed1-loopback.py --gnu /path/to/emacs-31.1
```

The full pinned `par-*.gnu` sweep matched 258 of 271 rows with a
15-second limit per row. Eight differed, four timed out, and one exited
with an error. A dump baked from the base checkout under the same reader
produced the same outcome on each of the 271 rows. The broader repository
check also reported failures.
The unsafe inventory was identical on the base and the branch at 3,836
findings, with the same four files outside the kernel inventory.
The standalone ELF was 35,276,776 bytes in both measured builds. The
rebuilt dump was 108,175,982 bytes, 39,698 bytes larger than the base
dump produced in a separate checkout. No new native entry points or
Rust changes were introduced. The 0.3% Ir limit remains unverified
because Callgrind was unavailable.
