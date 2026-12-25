# File-name handler census on r103

The NeLisp runtime dump was built from `bbd674d480b7145808e944ba98c14bf6ea539e00`.
The GNU reference was Emacs 31.1 with native compilation enabled, built
from `a360712c9d272d950d8d8255ef74570f7e90b7d9`. Callgrind 3.24.0 measured
the same byte-compiled expansion step on CPU 3. Both engines loaded Tramp,
enabled EPA and enabled auto-compression. The step expanded `../d/f.el`
against a 110-byte absolute base ending in `/a/b/c/d/`.

The Callgrind interval began after package setup and a warm-up expansion.
The table subtracts the zero-trip interval from the 4,000-trip interval and
divides by 4,000. NeLisp's native addresses were mapped through the linked
symbol table and the generated FXIR row table. Lisp call counts were also
checked with function-cell wrappers in a separate process.

| Engine and function | Source at measurement | Calls per expansion | Self Ir per expansion |
| --- | --- | ---: | ---: |
| NeLisp full step including loop | | | 298,201 |
| `nelisp--expand-file-name-dispatch` | `scripts/nelisp-stdlib-prelude.el:3032` | 1 | 1,620 |
| `nelisp--expand-file-name-slow` | `scripts/nelisp-stdlib-prelude.el:2931` | 1 | 1,176 |
| `nelisp--find-file-name-handler` | `scripts/nelisp-stdlib-prelude.el:2750` | 3 | 1,737 |
| `nelisp--local-path-misses-remote-handlers-p` | `scripts/nelisp-stdlib-prelude.el:2705` | 4 | 3,638 |
| `nelisp--non-remote-file-name-p` | `scripts/nelisp-stdlib-prelude.el:2689` | 5 | 3,621 |
| `nelisp--expand-file-name-posix` | `scripts/nelisp-stdlib-prelude.el:2890` | 1 | Shared VM |
| `nelisp--file-name-trim-directory` | `scripts/nelisp-stdlib-prelude.el:2847` | 1 | Shared VM |
| `nelisp--normalize-absolute-file-name` | `scripts/nelisp-stdlib-prelude.el:2823` | 1 | Shared VM |
| `m5_fx_run_body` | `scripts/nelisp-standalone-build.el:35477` | | 54,324 |
| `wf_eqd` and `wf_eqd_cons` | `scripts/nelisp-standalone-build.el:21268`, `:21307` | | 30,400 |
| `m5_string_search` | `scripts/nelisp-standalone-build.el:33074` | | 8,098 |
| `nlre--handler-match` and `string-match` | `lisp/nelisp-stdlib-regexp.el:4760` | 0 | 0 |
| GNU full step including loop | | | 39,006 |
| `Fexpand_file_name` | `src/fileio.c:994` | 1 | 1,186 |
| `Ffind_file_name_handler` | `src/fileio.c:370` | 3 | 678 |
| `fast_string_match_internal` | `src/search.c:485` | 15 | 645 |
| `re_match_2_internal` | `src/regex-emacs.c:4072` | | 19,288 |

NeLisp consults `file-name-handler-alist` four times. The initial clean
expansion attempt checks its cached registration snapshot once. The slow
path then checks it again on each lookup for the original name, the
absolute base and the normalized result. There are no recursive expansion
calls for this absolute base. With the warm cache, each proof compares the
alist to its saved deep snapshot rather than reclassifying the patterns.
The proof accounts for about 62,637 inclusive Ir per expansion.

`nelisp--local-path-misses-remote-handlers-p` does not rescan the alist per
component. The separate non-remote-name test scans the first path component
and runs five times. The normalizer performs its component walk without
calling the handler code. NeLisp has the three public packages' handlers
and two copies of the quoting entry in this dump. Its warm proof avoids
every regexp attempt on this expansion.

GNU consults its five registrations at each of the three lookups
(`src/fileio.c:1054`, `:1116`, `:1753`), for 15 regexp attempts and
zero matches. Each regexp is attempted once per lookup. GNU 31.1 calls the
matcher before testing the operation property or the inhibition list
(`src/fileio.c:404`–`:417`). The measured case gives those checks no
match to filter.
