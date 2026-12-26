# Handoff of lane cloud/net3 (https end to end, networking on Windows)

Base: origin/lane/cloud-base-r188c, with cloud/network1 and cloud/tls2 merged. The owner moved the
lane, so work stopped in the middle. Delete this file and handoff-net3/ before the lane is merged.

## Done and pushed
- Item 1 (commit "Networking: one portable socket layer ..."): native `nl_os_net_call` behind
  `nelisp-portable-syscall`. tools/net-wine-loopback.sh: 13 rows, same output on Linux and under wine.
  ERT nelisp-net-portable 5/5, nelisp-standalone-target 143/143. macOS: source test only, never run.
- Item 2 (commit "TLS on live network processes ..."): rows net3-tls, net3-tls-missing,
  gnutls-session, network-io, network-connect, network-url match GNU. They were run with
  `--load-source` over an older dump, not from a dump that holds the final sources.
- ns-inventory and ns-gate passed at item 1; the other `make` gates passed before that commit.

## Half done (in the WIP commit)
- Item 3, url over https: par-net3-https matches GNU in all rows (loaded sources, old dump). Needed
  packages/emacs-lib-core/src/mm-archive.el, an unchanged GNU copy, as vendor/ lacks it.
- Item 3, package.el: par-net3-package did NOT match at its last run. Two causes found:
  1. `package--builtin-versions` was nil: "This package requires Emacs version 25.1". Fixed in
     nemacs-gnu-startup.el with GNU's 81 entries. NOT verified: it needs a new dump.
  2. `(wrong-type-argument stringp nil)` in epg-wait-for-completion: `process-buffer` is nil after a
     subprocess ends. Seen only when the adapter's source is loaded over the dump
     (/tmp/k3 probe); from the dump alone it is right. So probably a test artefact, to confirm.
- Item 4: test/par-net3-apps.el/.gnu written; GNU gave the same 11 rows in two runs. Never run on NeLisp.
- Item 5: test/par-net3-sockets.el/.gnu written; three GNU runs of the version before a small
  clean-up agreed. NO implementation yet: `:type` still signals "Unsupported connection type".

## Exact next step
1. `bash handoff-net3/bake.sh` (writes build/net3.dump; ends with "BAKE rc=" in /tmp/bake.log). The
   last bake was stopped unfinished, so any build/net3.dump there is older than these sources.
2. `handoff-net3/r.sh net3-package net3-https net3-apps net3-tls net3-tls-missing`, without -l;
   `handoff-net3/d.sh ROW` shows the difference. Fix, commit items 3 and 4 separately, push.
3. Item 5, in nelisp-process-adapter.el (`nelisp-net--make`, `--try-address`, `--open-socket`, `--read`,
   `--flush`, `--send-eof`, `process-contact`, subfeatures). Findings from process.c:
   - Datagram (type 2): no listen and no connect; clients set no options; status stays open. Keep the
     peer address as octets of the socket's own length (zeros for a server, or its :remote); recvfr
     overwrites it. Ops `sendto` and `recvfr` exist already. EMSGSIZE is "Sending datagram", the
     process stays open. A packet must go out whole; the arena is 72 kB, larger needs op "map".
     process-send-eof returns the process. set-process-datagram-address: nil if the length differs.
   - Seqpacket is type 5. emacs-cc-process-1.el and -2.el hold stub datagram functions to replace.
   - Lookup with :nowait: getaddrinfo_a(GAI_NOWAIT) and gai_error, only where the C library has them;
     GNU looks up synchronously elsewhere. Status `connect` meanwhile, no descriptor, process-contact
     waits unless NO-BLOCK. Failure: status failed, code "Name lookup of HOST failed", no sentinel.
     TLS boots after the connect. `nelisp-net-source-p` needs fd >= 0: the wait must see lookups too.
4. Then: par-process-* rows (emacs-process.el changed), process-adapter ERT on the runtime (all 17 skip
   on host Emacs), regenerate scripts/nl-ns-accepted.el, all `make` gates, tools/ai/preflight.sh.

## Commands and traps
- Build: `make standalone-reader-dynamic NELISP_BUILD_EMACS=emacs NELISP_STANDALONE_FORCE_REBUILD=1`.
  target/ and build/ are not in git: a new container builds first. The scripts here use
  /home/user/nelisp and /tmp paths. w.sh runs target/nelisp-win.exe under wine (prefix /tmp/wp).
- The bake fails with "bake inputs changed during replay" if packages/ or scripts/ change meanwhile.
- wine aborts with the large session environment: use `env -i`. rc 53 means winsqlite3.dll is missing;
  a stand-in is e_sqlite3.dll of NuGet sqlitepclraw, named by NELISP_TEST_SQLITE_DLL.
- Always `timeout` and `</dev/null` for GNU: it hung once in par-net3-tls, and it dies of SIGPIPE on
  :nowait clear text to a refused port, so those rows are left out.
- Regenerate accepted names: `NL_NS_GATE_WRITE=1 emacs -Q --batch -L packages/nl-prelude/src
  -L packages/nl-condition/src -L packages/nl-ns/src -l scripts/nl-ns-gate.el`.
- Decision: a process that asked for TLS never becomes a plain one after failure or gnutls-deinit.
