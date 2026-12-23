# Native short regexp calls

## Measurement and instruction budgets

Use Callgrind 3.24.0 on GNU Emacs 31.1 and the r180 runtime at `be460b2fa`,
built with `standalone-reader` and the batch runtime dump.
Compile the entire loop with each engine's byte compiler. Warm one trip, then
subtract the zero-trip run from the 20,000-trip run and divide by 20,000.
The matched forward and backward rows insert `some words here and foo-bar there\n`
40 times and reset point to 1 and 60 respectively. Keep the inherited `rxcall-*`
workloads as controls. The emoji rows both search `😀abc 日本語\n` repeated 40
times. The replace row performs a capture expansion and a single replacement
per trip, using a replacement of the same text so the next trip has the same input.

| Self-gate row | GNU 31.1 Ir | r180 Ir | Target Ir |
| --- | ---: | ---: | ---: |
| `rxcall-forward-matched` | 2,498 | 14,717 | 2,400 |
| `rxcall-backward-matched` | 3,072 | 31,313 | 3,000 |
| `rxcall-string-hit` | 2,135 | 12,325 | 2,100 |
| `rxcall-string-miss` | 2,159 | 8,475 | 2,159 |
| `rxcall-string-p` | 2,263 | 8,274 | 2,263 |
| `rxcall-string-p-miss` | 2,351 | 7,147 | 2,351 |
| `rxcall-looking-at` | 3,113 | 6,054 | 3,113 |
| `rxcall-looking-at-p` | 1,937 | 3,731 | 1,937 |
| `rxcall-forward-symbol` | 2,859 | 30,756 | 2,859 |
| `rxcall-forward-word` | 2,431 | 36,398 | 2,431 |
| `rxcall-forward-kana` | 3,251 | 16,108 | 3,251 |
| `rxcall-forward-japanese-word` | 3,676 | 43,049 | 3,676 |
| `rxcall-forward-emoji-ascii` | 2,805 | 15,194 | 2,805 |
| `rxcall-forward-emoji-word` | 2,410 | 37,843 | 2,410 |
| `rxcall-replace` | 7,907 | 157,367 | 7,907 |
| `rxcall-forward` | 2,584 | 14,768 | 2,584 |
| `rxcall-backward` | 6,574 | 33,086 | 6,574 |

Budgets below are ceilings, in instructions per trip. The caller allowance
includes the loop and `goto-char` on the two buffer searches.

| Trip | Caller and entry | State and lookup | Matcher | Publish and return | Total |
| --- | ---: | ---: | ---: | ---: | ---: |
| Forward range | 450 | 270 | 1,330 | 350 | 2,400 |
| Short string with capture | 300 | 250 | 1,220 | 330 | 2,100 |
| Backward range | 450 | 270 | 1,930 | 350 | 3,000 |

For other rows use the GNU measurement as the ceiling. Predicate rows spend
the publication budget on caller, lookup and matching. Treat `replace-match`
as an end-to-end consumer of the packed result and report its own cost.

## Entry and fallback

One word-argument leaf per public name. Wire the byte-code direct-call
dispatcher and the function-object argv dispatcher used by `funcall` to the
same leaf. Proposed direct-call IDs are 390 `string-match`, 391 `string-match-p`,
392 `re-search-forward`, 393 `looking-at`, 394 `looking-at-p`, and 395
`re-search-backward`. Named calls resolve the live function cell, so an advised
or replaced definition still runs. Preserve the identity of function objects
already stored by the caller. Avoid changing frame,
debugger or backtrace behavior. When the usual dispatcher requires an observer
frame that the leaf cannot provide, use the ordinary call.

The leaf returns a Lisp word or an out-of-band decline. Decline resumes the
existing implementation with the original arguments. Resolve all argument,
state and program guards before publishing registers, moving point, running
hooks or calling Lisp. An unsupported matcher result may write only private
scratch. A cold cache is a decline. Let the existing compilation path offer
its accepted program on return, with the context it was compiled under.
Measure warmed declines against the same base inputs, with a 300-instruction
overhead limit including dispatch and fallback.

## Cache and effective state

Keep a small GC-visible ring of entries per compatible matcher mode. A row
contains the regexp object, a private copy, the validity word, the program and
its capture and syntax requirements. Try identity plus validity first, then
other ring entries, then `equal` on the private copy under equivalent context.
Fresh equal regexps may reuse the program. After mutation, even the same object
must pass the snapshot comparison before reuse. Age entries on the fill path.

Keep the effective context in a fixed, rooted record per execution environment.
The fast entry reads its validity word once. A change assigns a fresh serial,
or marks the record invalid until the existing Lisp path resolves its context.
Reuse a serial across buffers only for provably equivalent contexts. Clear the
ring before counter reuse, and on image restore. Keep program metadata and
scratch in rooted words, with the normal write barrier for heap references.

| Field | Writer and invalidation |
| --- | --- |
| Effective `case-fold-search` | Variable set/default/local operations and dynamic bind/unbind. Refresh on current-buffer changes or when the effective binding is restored. |
| Case table and translation | `set-case-table`, `set-standard-case-table`, table and extra-slot mutations, and the translate resolver. Invalidate the old table proof before any reuse, including after changing a parent table or redefining the resolver. |
| Syntax and category tables | Table setters, table/parent slot mutations and buffer switches. Refresh matcher maps on the existing cold path and discard their validity when a writer changes the proof. |
| Regexp contents | String writes (`aset`, `fillarray`, byte writes and text replacement through string storage) invalidate identity proofs before the old program can execute. Use a string-mutation generation independent of point moves. |
| `search-spaces-regexp`, `inhibit-changing-match-data` | Assignment, default/local operations and bind/unbind through the same value-cell paths as `case-fold-search`. The initial leaf declines active space substitution and honors inhibition. |
| Properties and capture context | Property edits, storage replacement, propertization and the effective values of `parse-sexp-lookup-properties`, `syntax-propertize-function`, `syntax-propertize--done`, `char-property-alias-alist` and `default-text-properties` invalidate syntax proof. Dynamic capture tracking and regexp instrumentation use the reference path. |
| Definition and advice | `fset`, `defalias`, `fmakunbound`, advice installation/removal and function-cell restore use the existing function epoch and live dispatch guards. Refresh any context assumptions about helper calls after an epoch change. |
| Current buffer, bounds, point and text | Buffer selection changes the effective record. Read the selected buffer's live narrowing, pending point, gap and text descriptors. Point moves and text-only edits need no program invalidation. |

Cover interpreted, byte-code and native setters, aliases, variable watchers,
nonlocal unwind and timer/callback execution. Where a setter cannot maintain
an effective value cheaply, invalidate its record and resolve it on the
existing path. Test each retained guard with a version that omits it.

## Execution and publication

Feed both gap halves to the existing matcher as logical byte spans. Translate
character positions once, using the buffer's byte/character data. Use the
narrowed region as the subject and clamp the search bound on the correct side
of point. Initially admit COUNT `nil` or 1 and ordinary fixnum or nil bounds.
Leave marker and unsupported bounds to the reference implementation. For a
miss, NOERROR `t` returns nil at the original point, `nil` raises through the
reference path, and other non-nil values move point to the effective bound.
Anchored calls leave point alone. Preserve empty matches at either edge.
Use the matcher's UTF-8 character path for multibyte spans, including astral
characters. For syntax or category programs use current tables only with a
valid property proof. Decline property-sensitive cases that require a lookup,
propertizer callback or context outside the admitted span.

Publish a single logical match record with provenance and packed offsets for
the participating groups. Preserve the existing immediate whole-match format
where it fits. For several groups publish an owned snapshot of offsets and
unmatched sentinels. Expand to lists or markers on demand, following the same
marker creation, buffer provenance and edit behavior as the existing
match-data accessors. Consumers include `replace-match`, save/restore,
`match-beginning` and `match-end`. A predicate publishes nothing. Keep matcher
scratch private to the invocation, separate from published match data. Use the
reference path when publication or point movement would invoke a Lisp watcher.

On an admitted hit the wrappers `nlre--string-match-entry`,
`nlre--string-match-p-entry`, `nlre--re-search-forward-cls` and the reference
backward and looking-at entries are bypassed. The hot route also bypasses
`nlre--nat-bsearch`, `nlre--nat-program-syn`, `nlre--nat-forward-text`,
`nlre--nat-searchable-text`, `nlre--nat-run-buffer` and `nlre--nat-publish`.
Keep these helpers where the reference path and other callers still use them.
