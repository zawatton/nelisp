# Loopback receive on r58

Linux x86-64, standalone reader built from `5ba1637bc` and the changed
process-event and syscall-shim sources loaded in batch. The batch probe
selected the shared `accept-process-output` owner and supplied the
existing raw nanosleep helper as its fallback. GNU Emacs 31.1 ran with
`-Q --batch`. A Python 3 isolated-mode HTTP handler bound to 127.0.0.1
served a 10,000,000-byte ASCII body and a 45-byte HTTP header.
The timer starts just before sending the GET on an established
connection and stops when the full response arrives. The filter counts
bytes and invocations. Buffer delivery uses the default process filter.
The batch probe checks the exact response byte count.

| Destination | NeLisp median (5) | GNU 31.1 median (7) |
|---|---:|---:|
| Process buffer | 170.6 ms | 13.7 ms |
| Counting filter | 191.7 ms | 149.4 ms |

NeLisp ranges were 141.9–256.9 ms into the buffer and 125.9–285.6 ms
through the filter. The owner’s earlier GNU reference was 109 ms.
The measurements exclude the connect and runtime startup. GNU and
NeLisp ran on the same host while build jobs were active. The GNU
buffer and filter rows varied substantially, so use the numbers as a
census of the current path. NeLisp still exceeded the 109 ms reference
by 1.57× into the buffer and 1.76× through the filter.

The counting filter took a median of 205 callbacks on NeLisp and 180 on
GNU. In a separate traced NeLisp request, the socket used `read(2)` and
the filtered `strace -f -c` process summary counted 205 polls, 253 reads
including startup, and zero `recvfrom` calls. The socket requests use
`read-process-output-max`, which defaults to 65,536 bytes. Short reads
can produce more than 153 callbacks.

`nl-ffi-read-bytes PTR N` now copies exactly N bytes from a live shim
allocation into a separately owned unibyte string via the existing
`ptr-read-bytes` primitive. The standalone memory probe checked a zero
length, negative and out-of-bounds sizes, and bytes 0, 1, 128 and 255
after freeing the source allocation. The native entry table is
unchanged.
