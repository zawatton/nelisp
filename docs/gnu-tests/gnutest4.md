# GNU tests, part gnutest4

GNU Emacs 31.1 `test/lisp/{progmodes,textmodes,org,vc,net,gnus,cedet,erc}`,
run with `tools/ai/gnu-test-run.py`: one process per file, GNU's own ert.el,
no network but loopback, `:expensive-test`, `:unstable` and `:nativecomp`
left out. A test counts only if it passes on GNU batch on the same machine.

Passing on GNU: 1571. Passing here before the fixes of this branch: 1335
(base `lane/cloud-base-r188c` with the runner). After the first round: 1509;
after merging `lane/cloud-base-r188d` and the second round: 1539.

The runtime side also gets GNU's `lisp/` directory at the end of
`load-path`, since `vendor/emacs-lisp` holds only part of it; libraries the
runtime ships are still found first.

## The 27 that still fail

Each of them passes on GNU batch and not here.

| tests | n | cause |
|---|---|---|
| gnutls-tests (all six) | 6 | `gnutls-available-p` is nil; `cloud/net3-s` brings TLS |
| network-stream echo-server-nowait, open-gnutls-stream-new-api-errors; erc-scenarios-stamp date-mode/left-and-right | 3 | `:nowait` connects at once, so ERC never sees `connect` and prints no "Opening connection"; TLS. Both in `cloud/net3-s` |
| network-stream make-local-unix-server | 1 | skipped: `featurep` reports neither `:family local` nor `:server t`; `cloud/net3-s` declares both and brings `process-contact` |
| nsm-check-local-subnet-ipv4 | 1 | `network-lookup-address-info` answers nil until `cloud/net3-s`; `network-interface-list` answers nil too and that branch does not define it (not done: needs SIOCGIFCONF, and GNU also lists IPv6) |
| eww-tests (seven) | 7 | skipped: no libxml2 HTML parser (`libxml-parsing-missing`) |
| shr rendering | 1 | the same: `libxml-parse-html-region` answers nil |
| shr use-cookies | 1 | `public-suffix-list-missing` |
| srecode-utest-project, -template-output | 2 | `vendor/emacs-etc` has no `srecode/` templates (`srecode-templates-missing`) |
| erc essential-hook-ordering, find-mode, find-group/realistic, update-modules/realistic | 4 | they start `invocation-name` as a second Emacs; the bare binary takes no `-Q -batch -l` with the editor loaded (`invocation-name-not-emacs`) |
| gdb-mi-parse-value | 1 | an ASCII-only multibyte string cannot be told from a unibyte one (`ascii-strings-are-unibyte`) |

Since that list: git07 and git08 hung because a synchronous child (`call-process` with a
changed environment or an error file) left a process record that stayed a wait source for ever
(`par-silent-child-wait`); git09 failed behind them because reselecting the selected window from
another buffer moved point (`par-reselect-window-point`); ecomplete needed iso-2022-7bit, of which
the ASCII and Japanese parts are now coded (`par-iso-2022-7bit`).

## Cost of eager expansion on source loads (not recovered)

Loading `bytecomp.el` from source costs 1209 M instructions with eager
expansion and 1111 M without (+8.8 %, `tools/ai/native-profile.py`). The
difference is the full `macroexpand-all` walk in byte code. Running
`macroexp.el` through the word VM instead costs 1750 M, so the baked choice
stays. Eager expansion is still on; the old cost is not reached.

<!-- table -->

Tests passing on GNU: 1571; of these passing on NeLisp: 1539.

| file | GNU tests | pass | fail | skip | xfail | GNU crash/timeout | NeLisp tests | pass | fail | skip | xfail | NeLisp crash/timeout | GNU pass, pass here |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| lisp/cedet/cedet-files-tests | 1 | 1 | 0 | 0 | 0 |  | 1 | 1 | 0 | 0 | 0 |  | 1 |
| lisp/cedet/semantic-utest | 9 | 6 | 0 | 3 | 0 |  | 9 | 6 | 0 | 3 | 0 |  | 6 |
| lisp/cedet/semantic-utest-c | 1 | 1 | 0 | 0 | 0 |  | 1 | 1 | 0 | 0 | 0 |  | 1 |
| lisp/cedet/semantic-utest-ia | 17 | 17 | 0 | 0 | 0 |  | 17 | 17 | 0 | 0 | 0 |  | 17 |
| lisp/cedet/semantic/bovine/gcc-tests | 11 | 11 | 0 | 0 | 0 |  | 11 | 11 | 0 | 0 | 0 |  | 11 |
| lisp/cedet/semantic/format-tests | 1 | 1 | 0 | 0 | 0 |  | 1 | 1 | 0 | 0 | 0 |  | 1 |
| lisp/cedet/semantic/fw-tests | 1 | 1 | 0 | 0 | 0 |  | 1 | 1 | 0 | 0 | 0 |  | 1 |
| lisp/cedet/srecode-utest-getset | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/cedet/srecode-utest-template | 2 | 2 | 0 | 0 | 0 |  | 2 | 0 | 2 | 0 | 0 |  | 0 |
| lisp/cedet/srecode/document-tests | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/cedet/srecode/fields-tests | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-button-tests | 5 | 5 | 0 | 0 | 0 |  | 5 | 5 | 0 | 0 | 0 |  | 5 |
| lisp/erc/erc-dcc-tests | 10 | 10 | 0 | 0 | 0 |  | 10 | 10 | 0 | 0 | 0 |  | 10 |
| lisp/erc/erc-fill-tests | 1 | 1 | 0 | 0 | 0 |  | 1 | 1 | 0 | 0 | 0 |  | 1 |
| lisp/erc/erc-goodies-tests | 12 | 8 | 4 | 0 | 0 |  | 12 | 8 | 4 | 0 | 0 |  | 8 |
| lisp/erc/erc-join-tests | 15 | 15 | 0 | 0 | 0 |  | 15 | 15 | 0 | 0 | 0 |  | 15 |
| lisp/erc/erc-match-tests | 17 | 17 | 0 | 0 | 0 |  | 17 | 17 | 0 | 0 | 0 |  | 17 |
| lisp/erc/erc-networks-tests | 44 | 44 | 0 | 0 | 0 |  | 44 | 44 | 0 | 0 | 0 |  | 44 |
| lisp/erc/erc-nicks-tests | 16 | 16 | 0 | 0 | 0 |  | 16 | 16 | 0 | 0 | 0 |  | 16 |
| lisp/erc/erc-notify-tests | 4 | 4 | 0 | 0 | 0 |  | 4 | 4 | 0 | 0 | 0 |  | 4 |
| lisp/erc/erc-sasl-tests | 9 | 9 | 0 | 0 | 0 |  | 9 | 9 | 0 | 0 | 0 |  | 9 |
| lisp/erc/erc-scenarios-auth-source | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-association | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-association-nick | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-association-query | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-association-samenet | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-attach | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-auto-recon | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-buffer-display | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-chan-modes | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-compat-rename-bouncer | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-kill-on-part | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-local-module-modes | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-local-modules | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-misc-regressions | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-netid-bouncer | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-netid-bouncer-id | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-netid-bouncer-recon-base | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-netid-bouncer-recon-both | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-netid-bouncer-recon-id | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-netid-samenet | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-query-participants | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-reconnect | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-renick | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-reuse-buffers | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-send-message | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-split-line | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-statusmsg | 1 | 1 | 0 | 0 | 0 |  | 1 | 1 | 0 | 0 | 0 |  | 1 |
| lisp/erc/erc-scenarios-base-unstable | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-upstream-recon-soju | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-base-upstream-recon-znc | 1 | 1 | 0 | 0 | 0 |  | 1 | 1 | 0 | 0 | 0 |  | 1 |
| lisp/erc/erc-scenarios-display-message | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-fill-wrap | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-ignore | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-internal | 14 | 14 | 0 | 0 | 0 |  | 14 | 14 | 0 | 0 | 0 |  | 14 |
| lisp/erc/erc-scenarios-join-auth-source | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-join-display-context | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-join-netid-newcmd | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-join-netid-newcmd-id | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-join-netid-recon | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-join-netid-recon-id | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-join-timing | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-keep-place-indicator | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-keep-place-indicator-trunc | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-log | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-log-options | 2 | 2 | 0 | 0 | 0 |  | 2 | 2 | 0 | 0 | 0 |  | 2 |
| lisp/erc/erc-scenarios-match | 2 | 2 | 0 | 0 | 0 |  | 2 | 2 | 0 | 0 | 0 |  | 2 |
| lisp/erc/erc-scenarios-misc | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-misc-commands | 1 | 1 | 0 | 0 | 0 |  | 1 | 1 | 0 | 0 | 0 |  | 1 |
| lisp/erc/erc-scenarios-nicks-track | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-prompt-format | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-sasl | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-scrolltobottom | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-scrolltobottom-relaxed | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-services-misc | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-spelling | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-scenarios-stamp | 3 | 3 | 0 | 0 | 0 |  | 3 | 2 | 1 | 0 | 0 |  | 2 |
| lisp/erc/erc-scenarios-status-sidebar | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/erc/erc-services-tests | 17 | 14 | 0 | 3 | 0 |  | 17 | 14 | 0 | 3 | 0 |  | 14 |
| lisp/erc/erc-stamp-tests | 12 | 12 | 0 | 0 | 0 |  | 12 | 12 | 0 | 0 | 0 |  | 12 |
| lisp/erc/erc-tests | 102 | 97 | 5 | 0 | 0 |  | 102 | 93 | 9 | 0 | 0 |  | 93 |
| lisp/erc/erc-track-tests | 16 | 16 | 0 | 0 | 0 |  | 16 | 16 | 0 | 0 | 0 |  | 16 |
| lisp/gnus/gnus-group-tests | 1 | 1 | 0 | 0 | 0 |  | 1 | 1 | 0 | 0 | 0 |  | 1 |
| lisp/gnus/gnus-icalendar-tests | 5 | 5 | 0 | 0 | 0 |  | 5 | 5 | 0 | 0 | 0 |  | 5 |
| lisp/gnus/gnus-search-tests | 4 | 4 | 0 | 0 | 0 |  | 4 | 4 | 0 | 0 | 0 |  | 4 |
| lisp/gnus/gnus-test-headers | 2 | 2 | 0 | 0 | 0 |  | 2 | 2 | 0 | 0 | 0 |  | 2 |
| lisp/gnus/gnus-tests | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/gnus/gnus-util-tests | 4 | 4 | 0 | 0 | 0 |  | 4 | 4 | 0 | 0 | 0 |  | 4 |
| lisp/gnus/message-tests | 7 | 6 | 0 | 1 | 0 |  | 7 | 6 | 0 | 1 | 0 |  | 6 |
| lisp/gnus/mm-decode-tests | 3 | 3 | 0 | 0 | 0 |  | 3 | 3 | 0 | 0 | 0 |  | 3 |
| lisp/gnus/mml-sec-tests | 16 | 13 | 0 | 2 | 1 |  | 16 | 13 | 0 | 2 | 1 |  | 13 |
| lisp/gnus/nnrss-tests | 3 | 3 | 0 | 0 | 0 |  | 3 | 3 | 0 | 0 | 0 |  | 3 |
| lisp/net/browse-url-tests | 13 | 13 | 0 | 0 | 0 |  | 13 | 13 | 0 | 0 | 0 |  | 13 |
| lisp/net/dbus-tests | 18 | 0 | 0 | 16 | 2 |  | 18 | 0 | 0 | 16 | 2 |  | 0 |
| lisp/net/dig-tests | 1 | 1 | 0 | 0 | 0 |  | 1 | 1 | 0 | 0 | 0 |  | 1 |
| lisp/net/eudc-tests | 11 | 9 | 0 | 2 | 0 |  | 11 | 8 | 1 | 2 | 0 |  | 8 |
| lisp/net/eww-tests | 13 | 13 | 0 | 0 | 0 |  | 13 | 6 | 0 | 7 | 0 |  | 6 |
| lisp/net/gnutls-tests | 6 | 6 | 0 | 0 | 0 |  | 6 | 0 | 0 | 6 | 0 |  | 0 |
| lisp/net/hmac-md5-tests | 1 | 1 | 0 | 0 | 0 |  | 1 | 1 | 0 | 0 | 0 |  | 1 |
| lisp/net/mailcap-tests | 15 | 14 | 0 | 0 | 1 |  | 15 | 14 | 0 | 0 | 1 |  | 14 |
| lisp/net/network-stream-tests | 27 | 11 | 0 | 16 | 0 |  | 27 | 8 | 1 | 18 | 0 |  | 8 |
| lisp/net/newsticker-tests | 7 | 7 | 0 | 0 | 0 |  | 7 | 7 | 0 | 0 | 0 |  | 7 |
| lisp/net/nsm-tests | 2 | 1 | 0 | 1 | 0 |  | 2 | 0 | 1 | 1 | 0 |  | 0 |
| lisp/net/ntlm-tests | 3 | 1 | 0 | 2 | 0 |  | 3 | 1 | 0 | 2 | 0 |  | 1 |
| lisp/net/puny-tests | 8 | 8 | 0 | 0 | 0 |  | 8 | 8 | 0 | 0 | 0 |  | 8 |
| lisp/net/rcirc-tests | 2 | 2 | 0 | 0 | 0 |  | 2 | 2 | 0 | 0 | 0 |  | 2 |
| lisp/net/rfc2104-tests | 2 | 2 | 0 | 0 | 0 |  | 2 | 2 | 0 | 0 | 0 |  | 2 |
| lisp/net/sasl-cram-tests | 1 | 1 | 0 | 0 | 0 |  | 1 | 1 | 0 | 0 | 0 |  | 1 |
| lisp/net/sasl-scram-rfc-tests | 2 | 2 | 0 | 0 | 0 |  | 2 | 2 | 0 | 0 | 0 |  | 2 |
| lisp/net/sasl-tests | 6 | 6 | 0 | 0 | 0 |  | 6 | 6 | 0 | 0 | 0 |  | 6 |
| lisp/net/secrets-tests | 5 | 0 | 0 | 4 | 1 |  | 5 | 0 | 0 | 4 | 1 |  | 0 |
| lisp/net/shr-tests | 5 | 4 | 0 | 1 | 0 |  | 5 | 2 | 3 | 0 | 0 |  | 2 |
| lisp/net/socks-tests | 10 | 10 | 0 | 0 | 0 |  | 10 | 10 | 0 | 0 | 0 |  | 10 |
| lisp/net/tramp-archive-tests | 10 | 3 | 0 | 6 | 1 |  | 10 | 3 | 0 | 6 | 1 |  | 3 |
| lisp/net/tramp-tests | 0 | 0 | 0 | 0 | 0 | load error | 0 | 0 | 0 | 0 | 0 | load error | 0 |
| lisp/net/webjump-tests | 7 | 7 | 0 | 0 | 0 |  | 7 | 7 | 0 | 0 | 0 |  | 7 |
| lisp/org/org-tests | 1 | 1 | 0 | 0 | 0 |  | 1 | 1 | 0 | 0 | 0 |  | 1 |
| lisp/progmodes/asm-mode-tests | 4 | 4 | 0 | 0 | 0 |  | 4 | 4 | 0 | 0 | 0 |  | 4 |
| lisp/progmodes/autoconf-tests | 4 | 4 | 0 | 0 | 0 |  | 4 | 4 | 0 | 0 | 0 |  | 4 |
| lisp/progmodes/bat-mode-tests | 5 | 5 | 0 | 0 | 0 |  | 5 | 5 | 0 | 0 | 0 |  | 5 |
| lisp/progmodes/bug-reference-tests | 4 | 4 | 0 | 0 | 0 |  | 4 | 4 | 0 | 0 | 0 |  | 4 |
| lisp/progmodes/c-ts-mode-tests | 4 | 0 | 0 | 4 | 0 |  | 4 | 0 | 0 | 4 | 0 |  | 0 |
| lisp/progmodes/cc-mode-tests | 3 | 3 | 0 | 0 | 0 |  | 3 | 3 | 0 | 0 | 0 |  | 3 |
| lisp/progmodes/compile-tests | 3 | 3 | 0 | 0 | 0 |  | 3 | 3 | 0 | 0 | 0 |  | 3 |
| lisp/progmodes/cperl-mode-tests | 64 | 64 | 0 | 0 | 0 |  | 64 | 64 | 0 | 0 | 0 |  | 64 |
| lisp/progmodes/csharp-mode-tests | 2 | 1 | 0 | 1 | 0 |  | 2 | 1 | 0 | 1 | 0 |  | 1 |
| lisp/progmodes/eglot-tests | 56 | 17 | 4 | 35 | 0 |  | 56 | 17 | 4 | 35 | 0 |  | 17 |
| lisp/progmodes/elisp-mode-tests | 65 | 47 | 13 | 4 | 1 |  | 65 | 47 | 13 | 4 | 1 |  | 47 |
| lisp/progmodes/elixir-ts-mode-tests | 1 | 0 | 0 | 1 | 0 |  | 1 | 0 | 0 | 1 | 0 |  | 0 |
| lisp/progmodes/etags-tests | 3 | 3 | 0 | 0 | 0 |  | 3 | 3 | 0 | 0 | 0 |  | 3 |
| lisp/progmodes/executable-tests | 3 | 3 | 0 | 0 | 0 |  | 3 | 3 | 0 | 0 | 0 |  | 3 |
| lisp/progmodes/f90-tests | 17 | 16 | 0 | 0 | 1 |  | 17 | 16 | 0 | 0 | 1 |  | 16 |
| lisp/progmodes/flymake-tests | 10 | 10 | 0 | 0 | 0 |  | 10 | 10 | 0 | 0 | 0 |  | 10 |
| lisp/progmodes/gdb-mi-tests | 1 | 1 | 0 | 0 | 0 |  | 1 | 0 | 1 | 0 | 0 |  | 0 |
| lisp/progmodes/glasses-tests | 7 | 7 | 0 | 0 | 0 |  | 7 | 7 | 0 | 0 | 0 |  | 7 |
| lisp/progmodes/go-ts-mode-tests | 6 | 0 | 0 | 6 | 0 |  | 6 | 0 | 0 | 6 | 0 |  | 0 |
| lisp/progmodes/grep-tests | 6 | 6 | 0 | 0 | 0 |  | 6 | 6 | 0 | 0 | 0 |  | 6 |
| lisp/progmodes/heex-ts-mode-tests | 1 | 0 | 0 | 1 | 0 |  | 1 | 0 | 0 | 1 | 0 |  | 0 |
| lisp/progmodes/hideshow-tests | 12 | 12 | 0 | 0 | 0 |  | 12 | 12 | 0 | 0 | 0 |  | 12 |
| lisp/progmodes/java-ts-mode-tests | 2 | 0 | 0 | 2 | 0 |  | 2 | 0 | 0 | 2 | 0 |  | 0 |
| lisp/progmodes/js-tests | 14 | 13 | 0 | 1 | 0 |  | 14 | 13 | 0 | 1 | 0 |  | 13 |
| lisp/progmodes/json-ts-mode-tests | 4 | 2 | 0 | 2 | 0 |  | 4 | 2 | 0 | 2 | 0 |  | 2 |
| lisp/progmodes/lua-mode-tests | 5 | 5 | 0 | 0 | 0 |  | 5 | 5 | 0 | 0 | 0 |  | 5 |
| lisp/progmodes/lua-ts-mode-tests | 6 | 0 | 0 | 6 | 0 |  | 6 | 0 | 0 | 6 | 0 |  | 0 |
| lisp/progmodes/m4-mode-tests | 3 | 3 | 0 | 0 | 0 |  | 3 | 3 | 0 | 0 | 0 |  | 3 |
| lisp/progmodes/make-mode-tests | 1 | 1 | 0 | 0 | 0 |  | 1 | 1 | 0 | 0 | 0 |  | 1 |
| lisp/progmodes/octave-tests | 1 | 1 | 0 | 0 | 0 |  | 1 | 1 | 0 | 0 | 0 |  | 1 |
| lisp/progmodes/opascal-tests | 1 | 1 | 0 | 0 | 0 |  | 1 | 1 | 0 | 0 | 0 |  | 1 |
| lisp/progmodes/pascal-tests | 2 | 2 | 0 | 0 | 0 |  | 2 | 2 | 0 | 0 | 0 |  | 2 |
| lisp/progmodes/peg-tests | 3 | 3 | 0 | 0 | 0 |  | 3 | 3 | 0 | 0 | 0 |  | 3 |
| lisp/progmodes/perl-mode-tests | 66 | 34 | 0 | 32 | 0 |  | 66 | 34 | 0 | 32 | 0 |  | 34 |
| lisp/progmodes/project-tests | 15 | 11 | 4 | 0 | 0 |  | 15 | 11 | 4 | 0 | 0 |  | 11 |
| lisp/progmodes/ps-mode-tests | 3 | 3 | 0 | 0 | 0 |  | 3 | 3 | 0 | 0 | 0 |  | 3 |
| lisp/progmodes/python-tests | 373 | 346 | 0 | 23 | 3 | crash (exit 255) | 373 | 346 | 1 | 23 | 3 |  | 346 |
| lisp/progmodes/ruby-mode-tests | 108 | 106 | 0 | 0 | 2 |  | 108 | 106 | 0 | 0 | 2 |  | 106 |
| lisp/progmodes/ruby-ts-mode-tests | 22 | 0 | 0 | 22 | 0 |  | 22 | 0 | 0 | 22 | 0 |  | 0 |
| lisp/progmodes/rust-ts-mode-tests | 3 | 0 | 0 | 3 | 0 |  | 3 | 0 | 0 | 3 | 0 |  | 0 |
| lisp/progmodes/scheme-tests | 1 | 0 | 0 | 0 | 1 |  | 1 | 0 | 0 | 0 | 1 |  | 0 |
| lisp/progmodes/sh-script-tests | 6 | 6 | 0 | 0 | 0 |  | 6 | 6 | 0 | 0 | 0 |  | 6 |
| lisp/progmodes/sql-tests | 32 | 27 | 0 | 5 | 0 |  | 32 | 27 | 0 | 5 | 0 |  | 27 |
| lisp/progmodes/subword-tests | 2 | 2 | 0 | 0 | 0 |  | 2 | 2 | 0 | 0 | 0 |  | 2 |
| lisp/progmodes/tcl-tests | 7 | 7 | 0 | 0 | 0 |  | 7 | 7 | 0 | 0 | 0 |  | 7 |
| lisp/progmodes/typescript-ts-mode-tests | 2 | 0 | 0 | 2 | 0 |  | 2 | 0 | 0 | 2 | 0 |  | 0 |
| lisp/progmodes/which-func-tests | 1 | 1 | 0 | 0 | 0 |  | 1 | 1 | 0 | 0 | 0 |  | 1 |
| lisp/progmodes/xref-tests | 13 | 13 | 0 | 0 | 0 |  | 13 | 13 | 0 | 0 | 0 |  | 13 |
| lisp/textmodes/bibtex-tests | 2 | 2 | 0 | 0 | 0 |  | 2 | 2 | 0 | 0 | 0 |  | 2 |
| lisp/textmodes/conf-mode-tests | 11 | 11 | 0 | 0 | 0 |  | 11 | 11 | 0 | 0 | 0 |  | 11 |
| lisp/textmodes/css-mode-tests | 38 | 38 | 0 | 0 | 0 |  | 38 | 38 | 0 | 0 | 0 |  | 38 |
| lisp/textmodes/dns-mode-tests | 3 | 3 | 0 | 0 | 0 |  | 3 | 3 | 0 | 0 | 0 |  | 3 |
| lisp/textmodes/emacs-news-mode-tests | 1 | 1 | 0 | 0 | 0 |  | 1 | 1 | 0 | 0 | 0 |  | 1 |
| lisp/textmodes/fill-tests | 16 | 14 | 0 | 1 | 1 |  | 16 | 14 | 0 | 1 | 1 |  | 14 |
| lisp/textmodes/ispell-tests/ispell-aspell-tests | 5 | 1 | 0 | 4 | 0 |  | 5 | 1 | 0 | 4 | 0 |  | 1 |
| lisp/textmodes/ispell-tests/ispell-hunspell-tests | 5 | 0 | 0 | 5 | 0 |  | 5 | 0 | 0 | 5 | 0 |  | 0 |
| lisp/textmodes/ispell-tests/ispell-international-ispell-tests | 3 | 0 | 0 | 3 | 0 |  | 3 | 0 | 0 | 3 | 0 |  | 0 |
| lisp/textmodes/ispell-tests/ispell-tests | 66 | 46 | 1 | 7 | 12 |  | 66 | 46 | 1 | 7 | 12 |  | 46 |
| lisp/textmodes/ispell-tests/ispell-tests-common | 0 | 0 | 0 | 0 | 0 |  | 0 | 0 | 0 | 0 | 0 |  | 0 |
| lisp/textmodes/mhtml-mode-tests | 4 | 4 | 0 | 0 | 0 |  | 4 | 4 | 0 | 0 | 0 |  | 4 |
| lisp/textmodes/page-tests | 6 | 6 | 0 | 0 | 0 |  | 6 | 6 | 0 | 0 | 0 |  | 6 |
| lisp/textmodes/paragraphs-tests | 16 | 16 | 0 | 0 | 0 |  | 16 | 16 | 0 | 0 | 0 |  | 16 |
| lisp/textmodes/po-tests | 2 | 2 | 0 | 0 | 0 |  | 2 | 2 | 0 | 0 | 0 |  | 2 |
| lisp/textmodes/reftex-tests | 12 | 12 | 0 | 0 | 0 |  | 12 | 12 | 0 | 0 | 0 |  | 12 |
| lisp/textmodes/sgml-mode-tests | 10 | 10 | 0 | 0 | 0 |  | 10 | 10 | 0 | 0 | 0 |  | 10 |
| lisp/textmodes/texinfo-tests | 1 | 1 | 0 | 0 | 0 |  | 1 | 1 | 0 | 0 | 0 |  | 1 |
| lisp/textmodes/tildify-tests | 18 | 18 | 0 | 0 | 0 |  | 18 | 18 | 0 | 0 | 0 |  | 18 |
| lisp/textmodes/underline-tests | 2 | 2 | 0 | 0 | 0 |  | 2 | 2 | 0 | 0 | 0 |  | 2 |
| lisp/vc/add-log-tests | 4 | 4 | 0 | 0 | 0 |  | 4 | 4 | 0 | 0 | 0 |  | 4 |
| lisp/vc/diff-mode-tests | 14 | 14 | 0 | 0 | 0 |  | 14 | 14 | 0 | 0 | 0 |  | 14 |
| lisp/vc/ediff-diff-tests | 2 | 2 | 0 | 0 | 0 |  | 2 | 2 | 0 | 0 | 0 |  | 2 |
| lisp/vc/ediff-mult-tests | 1 | 1 | 0 | 0 | 0 |  | 1 | 1 | 0 | 0 | 0 |  | 1 |
| lisp/vc/ediff-ptch-tests | 2 | 2 | 0 | 0 | 0 |  | 2 | 2 | 0 | 0 | 0 |  | 2 |
| lisp/vc/emerge-tests | 2 | 0 | 0 | 2 | 0 |  | 2 | 0 | 0 | 2 | 0 |  | 0 |
| lisp/vc/log-edit-tests | 12 | 12 | 0 | 0 | 0 |  | 12 | 12 | 0 | 0 | 0 |  | 12 |
| lisp/vc/smerge-mode-tests | 1 | 1 | 0 | 0 | 0 |  | 1 | 1 | 0 | 0 | 0 |  | 1 |
| lisp/vc/vc-bzr-tests | 3 | 0 | 0 | 3 | 0 |  | 3 | 0 | 0 | 3 | 0 |  | 0 |
| lisp/vc/vc-cvs-tests | 13 | 13 | 0 | 0 | 0 |  | 13 | 13 | 0 | 0 | 0 |  | 13 |
| lisp/vc/vc-git-tests | 10 | 10 | 0 | 0 | 0 |  | 10 | 10 | 0 | 0 | 0 |  | 10 |
| lisp/vc/vc-hg-tests | 6 | 6 | 0 | 0 | 0 |  | 6 | 6 | 0 | 0 | 0 |  | 6 |
| lisp/vc/vc-tests/vc-test-misc | 15 | 15 | 0 | 0 | 0 |  | 15 | 15 | 0 | 0 | 0 |  | 15 |
| lisp/vc/vc-tests/vc-tests | 11 | 11 | 0 | 0 | 0 |  | 11 | 7 | 0 | 2 | 0 | timeout | 7 |
| total (199 files) | 1862 | 1571 | 31 | 232 | 27 |  | 1862 | 1539 | 46 | 248 | 27 |  | 1539 |

Profile of the walk alone (`tools/ai/native-profile.py`, `macroexp--expand-all` over the 
defuns of bytecomp.el, 141 M instructions a pass): the two byte-code engine loops are 60 M of
it, dynamic binding 9 M, the leaf fast path 3 M.  The primitives it calls are already cheap
(`macroexpand` of a plain call 900 instructions, `function-get` 1800).  What would help is a
native tier for `macroexp--expand-all` itself; `tools/ai/compall-gen.el` skips it as
`bytecode-no-source`, since its source is the vendored `macroexp.el`.  Not done.
