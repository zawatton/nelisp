# cxspeed6 handoff

## Counts

- GNU/runtime instruction shapes compared: 4 (three `file-attributes` paths and one multibyte absolute `expand-file-name` path).
- Current changed-definition comparison rows: 6; equal: 6. `par-file-speed-paths` is 20/20, `par-file-names2` 419/419, `par-file-name-local` 9/9, `par-file-name-handlers` 29/29, `par-file-name-tilde` 22/22, and `par-file-io` 170/170.
- Fixes completed: 1 committed (`make-auto-save-file-name` temp fallback); 1 current speed fix pending commit (`nelisp--expand-file-name-dispatch`).
- Census rows still pending: 25; current item still has a handler-dispatch design question.

## Current speed evidence

`file-attributes` multibyte path with an unibyte absolute default directory: GNU 26,660 Ir/op; runtime 130,397 before and 98,408 after (ratio 4.89 to 3.69). Isolated `expand-file-name` on the same multibyte absolute path with an unibyte absolute base: GNU 16,771; runtime 102,807 before and 69,317 after (ratio 6.13 to 4.13). With handler list nil, expanded-path runtime is 21,001 Ir/op. Profiles put `wf_eqd_cons`, `wf_eqd`, and `nelisp--non-remote-file-name-p` at the top.

## Design note and next step

The fast dispatch handles an absolute multibyte name without converting it through the slow expansion path. The default handler list still costs enough to leave this shape slower than GNU. A handler-dispatch redesign must preserve arbitrary file-name handlers and handler-list mutation semantics; target is at most 26,660 Ir/op on this corpus.

## Latest progress

Measured 3 additional shape rows: 500/5,000 sorted `directory-files`, plus 500-entry `directory-files-and-attributes`. Fixed `directory-files-and-attributes` by binding `default-directory` once and passing each returned name directly to `file-attributes`, removing one redundant `expand-file-name` per entry. GNU `dired.c` directly calls its internal file-attributes routine, so the per-entry Lisp handler lookup was also removed after the top-level directory handler check. A handler regression row confirms GNU behavior (zero per-entry handler calls). Comparison is 9/9 equal. Profile fell from 23,186,304 to 8,432,763 Ir/op (10.61x to 3.86x GNU). The remaining gap needs a compatible direct-stat design or native entry. Current `directory-files` ratios: 2.14x at 500 files and 1.44x at 5,000; unsorted 5,000-entry runtime was faster than GNU, so focus on sort path.

## Design decisions needed

`directory-files-and-attributes`: GNU C passes the open directory descriptor and raw dirent name into its stat helper. Runtime currently makes a Lisp `file-attributes` call per returned item. A new native batch stat entry should construct the same 12-element GNU attribute result and preserve `id-format`, symlink behavior, errors, full/relative names, and top-level handlers. Expected cost is at most 2.4M Ir/op for 500 entries (GNU 2.19M), down from 8.43M. This needs a portable native implementation design before adding another stat entry.

`file-name-all-completions`: GNU `dired.c` checks the encoded prefix against raw dirent bytes before allocating a Lisp string, and uses `d_type` to avoid stat calls for ordinary files/directories. Runtime's native raw scanner returns all 500 Lisp names before prefix filtering. A compatible native scanner extension that filters raw entries and exposes `d_type` should target at most 1.3M Ir/op (GNU 1.23M), down from 2.65M. It must preserve file-name coding, completion ignore-case/list rules, symlink directory detection, and handlers.

With prefix `f0004` (100 matches in the 500-file fixture), GNU measured 212,863 Ir/op and runtime 1,867,185 (8.77x); runtime top rows include VM dispatch, string allocation, and `compare-strings`. This confirms a native raw-prefix check plus entry-type return is needed for both completion shapes. Preserve `completion-regexp-list`, `completion-ignore-case`, symlink, coding and handler fallback rules; target <=250K Ir/op on the short-prefix shape.

`directory-files`: the runtime sort profile is dominated by `nl_readdir_sort_merge_w` and `m5_string_order_words`; the merge helper creates two string views for every comparison. GNU's `Fsort` compares through `string_cmp` directly. A native merge comparator that loads/compares the two cons-car string values without building temporary views should target at most 1.4M Ir/op at 500 entries (GNU 1.28M), and at most 26M at 5,000 entries (GNU 25.36M). It must keep Emacs string order for multibyte and unibyte names and be stable for equal names.

`locate-file`: the missing-name profile is 111K Ir/op versus 22K GNU. Runtime `locate-file-internal` expands each candidate and routes each one through `emacs-cc-census-files-w301--accessible-p`; there is already a canonical-directory/plain-relative-name fast path in `emacs-fns.el`. Use that path from the actual `locate-file-internal` owner only when expansion handlers cannot apply, retaining suffix, predicate, directory, and error behavior. Target at most 25K Ir/op for the local missing candidate.

An experiment loading the existing `emacs-fns.el` `locate-file` body cut the missing-candidate profile to 56.9K, but its no-predicate branch answers from `nelisp--syscall-stat` alone and skips GNU readability checks. It is not safe to install unchanged. The `locate-file-internal` experiment with only canonical concatenation was 86.7K, still faster than baseline but not enough; reverted it pending a combined access/stat primitive and an error/predicate design.

`insert-file-contents` 10 MB ASCII with default coding is 169.5M Ir/op versus GNU 146.9M. Top runtime costs are full-string search, allocation, and buffer insertion. A native read result carrying NUL/non-ASCII/CR metadata could remove repeated Lisp scans; target at most 150M while preserving coding, EOL, and NUL detection.

`dired-noselect` on 500 files with GNU ls-lisp measured 71,986 Ir/op; runtime measured 87,978,002. Runtime top costs are regex matching and per-entry text-property/list operations. A native Dired listing formatter that shares native directory stat data and writes rows without Lisp regex rescans should target <=100K Ir/op at 500 entries and <=1M at 5,000, while preserving long listings, marks, and filenames. The 5,000-file profile remains open.

The 5,000-file Dired runtime profile failed twice with `dired-noselect "/tmp/cxspeed6-census/dir5000"`: callgrind collected about 31.1B instructions then segfaulted from stack overflow at 8 MiB and again at 16 MiB stack. Marked as failed rather than a count. Next take `dired-mark-files-regexp` on 500 entries, then split Dired's 5,000-entry path by measuring `directory-files-and-attributes` and line-property construction separately.

`dired-mark-files-regexp` also failed twice under runtime callgrind for a 500-entry Dired buffer. The first used `(dired-mark-files-regexp "entry-.*")`; the retry used `(dired-mark-files-regexp "f.*\\.txt")` with a 64 MiB shell stack, but the empty-loop run still exited -11. GNU measured 75,102 Ir/op. Runtime count is unavailable; do not compare the GNU number to a failed runtime. Next move to `write-region` and read shapes, then return to this row with a profiler harness that avoids the Dired stack crash.

`write-region` on a 3-byte buffer with no visit/hooks measured 1.119M Ir/op versus GNU 395K. A guarded call to the captured native `write-region` primitive for nil START/END, nil VISIT, nonnumeric APPEND, and no active handler/annotation hooks cut it to 992K (2.51x GNU). The numeric append and VISIT shapes stay on the Lisp path: direct primitive probes returned non-GNU error/visit results for them. `par-file-io` remains 174/174. The remaining gap is mostly runtime call/VM overhead (`m5_fx_run_body`, `wf_vmproto_run`, bytecode frame); a fused native write entry would need to accept buffer ranges and coding system, preserve annotation, visit, append, and exact error semantics, and target <=450K Ir/op for this small write.

Latin-1 explicit read profiles at 1 KB and 10 KB measured GNU 1.063M/2.007M Ir/op versus runtime 184.712M/448.556M (173.9x/223.6x). Runtime top units are generic call/VM dispatch; the path reaches `decode-coding-string` and `emacs-stub--latin-1-convert`, which builds a Lisp character list, reverses it, then applies `string`. A 100 KB and 1 MB profile each exceeded ten minutes. This needs a dedicated native Latin-1 decoder with sizing, EOL conversion, and exact invalid coding/error behavior; expected cost is one byte scan plus one output pass, target within 1.2x GNU at 1 MB. Minimal operation: `(let ((coding-system-for-read 'latin-1-unix)) (with-temp-buffer (insert-file-contents FILE) (buffer-size)))`. Take other rows while that design remains open.

CRLF auto-EOL read: GNU 25.515M Ir/op; runtime 397.337M before, 195.544M after. Top runtime cost before was the regex engine (`m5_rx_plain_run`, `m5_rx_plain_scan`); GNU C `detect_eol` scans bytes directly. Replaced the later-bare-LF regexp check in `files--detect-eol` with direct searches for LF and previous-byte checks. `par-file-io` is 174/174. Remaining cost is in the Lisp read/decode/replace path; do not claim parity on performance. Next profile a Latin-1 path component to isolate `decode-coding-string`, and inspect native decoder support.

The explicit UTF-8 profile initially timed out twice (once with an unsuitable 625,000-short-line fixture and once with the corrected 100-byte-line fixture). Root cause evidence came from the 1 MB run: runtime spent 290.8M Ir/op versus GNU 11.06M in `files--decode-utf-8-strictly` converting ASCII bytes to multibyte and comparing the result. Changed `files--decode-sparse-utf-8` to return already-valid ASCII bytes directly when no non-ASCII byte exists. After the fix, 1 MB is 11.84M (1.07x GNU) and 10 MB is 107.0M (1.05x GNU). Other UTF-8 and error shapes pass the expanded `par-file-io` row 174/174. `perf` is unavailable. Latin-1 and CRLF shapes remain open.

Counts: 10 speed census rows recorded; equality checks: `par-directory-files-and-attrs` 9/9, `par-file-names2` 420/420, `par-file-name-handlers` 30/30; fixes committed 4. Remaining requested census shapes are still open. Next profile the `directory-files` sort path, then continue through remaining file, dired, VC, recentf, save-place, and desktop items.

## Additional item

Measured `file-truename` on a short local ASCII path at 64,640 Ir/op versus GNU 163,420 (runtime 0.40x). Measured `abbreviate-file-name` on a short path outside home at 67,643 versus GNU 28,195 (2.40x). In the GNU-compatible abbreviation implementation, `file-name-case-insensitive-p` expanded and dispatched the same local path even when no handler applies. Added a guarded early return for non-home strings with no directory abbreviation and no case-insensitivity handler; it keeps the full path for home candidates, handlers, and directory abbreviation rules. Profile is 19,160 Ir/op (0.68x GNU). The handler row and 420-row path test both match GNU. Next investigate `directory-files` sorting and continue the census.

Counts now: 20 measured speed census rows recorded plus three failed requested shapes; equality checks: `par-directory-files-and-attrs` 9/9, `par-file-names2` 420/420, `par-file-name-handlers` 30/30, `par-file-io` 174/174. Seven fixes are committed/pushed: auto-save temp fallback, multibyte absolute path expansion, directory attribute enumeration, abbreviation fast path, ASCII UTF-8 file decoding, simple native `write-region`, and CRLF EOL detection. Open census rows remain; next work insert-directory and dired.
