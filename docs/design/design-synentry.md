# Native entries for syntax motion

## Census

The control is r180, `be460b2faff699a6064dcabaf96b5b1ebec9371c`.
Run `bench/sexp1-census.el` through NeLisp with its runtime dump and
through GNU Emacs 31.1 with `-Q --batch -l`. Use one CPU and take the
best of three timed bytecode loops, including the same point reset on
both runtimes. `SEXP1_PROPERTIES=off` installs no syntax properties
and binds `parse-sexp-lookup-properties` to nil in both buffers.
The original setting runs the Lisp fixture's propertizer once and
leaves the text fixture at its mode default.

Whole-call microseconds on one Cloud CPU, Lisp buffer / text buffer.
NeLisp ran 2,000 iterations per sample and GNU ran 100,000.
Background load varied across samples, so use Ir for performance decisions.

| Operation | r180, original | r180, properties off | GNU, original | GNU, properties off |
|---|---:|---:|---:|---:|
| `forward-word` | 115.613 / 11.951 | 47.816 / 6.006 | 0.234 / 0.164 | 0.174 / 0.166 |
| `backward-word` | 111.816 / 14.781 | 41.793 / 7.807 | 0.277 / 0.181 | 0.176 / 0.177 |
| `forward-sexp` | 130.786 / 53.053 | 27.940 / 28.268 | 0.370 / 0.265 | 0.304 / 0.261 |
| `backward-sexp` | 177.442 / 51.295 | 55.340 / 48.826 | 0.625 / 0.367 | 0.430 / 0.421 |
| `scan-lists` | 98.028 / 43.983 | 27.477 / 25.290 | 0.289 / 0.206 | 0.255 / 0.211 |
| `scan-sexps` | 95.659 / 28.389 | 28.867 / 27.717 | 0.288 / 0.209 | 0.243 / 0.207 |
| `skip-syntax-forward` | 37.043 / 5.597 | 7.859 / 7.752 | 0.170 / 0.097 | 0.106 / 0.095 |
| `skip-chars-forward` | 3.473 / 7.481 | 5.399 / 5.151 | 0.095 / 0.064 | 0.063 / 0.062 |
| `forward-comment` | 17.338 / 15.093 | 15.648 / 13.101 | 0.182 / 0.053 | 0.125 / 0.053 |
| `char-syntax` | 4.059 / 4.073 | 4.073 / 3.848 | 0.037 / 0.036 | 0.035 / 0.035 |
| `syntax-ppss-uncached` | 154.003 / 110.793 | 117.053 / 106.727 | 2.784 / 2.530 | 3.025 / 2.709 |
| `parse-partial-sexp` | 23.005 / 48.225 | 22.459 / 35.147 | 1.215 / 1.188 | 1.484 / 1.480 |

Callgrind profiles subtract the N=0 run from N=2,000 and include the
bytecode caller and point reset. Run the new and existing rows with
`SELFGATE_IR_BACKEND=callgrind SELFGATE_IR_KEEP_WORK=1` and use
`tools/ai/callgrind-row-delta.py` to resolve their native owners.
[Per-function instruction counts](../../bench/synentry-r180-ir.tsv)

In the Lisp fixture, `forward-word` takes 209,415 Ir with properties and
148,387 Ir with lookup disabled. The native leaf rejects enabled property
lookup before scanning. With lookup disabled the Lisp mode's native
char-table still triggers the fallback because the word leaf only accepts
owned vector tables. Text mode uses an owned vector and takes 28,174 /
28,357 Ir. A separate Callgrind window measured 220,019 Ir per Lisp word
call with properties, both before and after padding the fixture by 340 KiB
beyond the visited text. The principal cost is fallback dispatch and
per-character work, including
`m5_fx_run_body`, `wf_vmproto_run` and `get-text-property`.

The existing `char-syntax` opcode freezes its bootstrap provider.
The GNU parity probe exposes that choice when a parent or child syntax
table is changed between two compiled calls.

## Scanner and entry points

Give each public operation a guarded direct entry from byte code.
Retain the public name and check its live function cell against the
canonical provider on entry, including for fixed GNU opcodes. An
advice wrapper, alias, or replacement goes through the normal call
path. Cache symbol identity across repeated calls only within the
runtime's heap compaction epoch. A direct entry may use the established
function epoch to cache a successful identity check.

Share the gap cursor and syntax lookup between the entries. The cursor
tracks character position, byte position, the current contiguous span
before or after the gap, and the accessible bounds. Decode multibyte
characters only in the visited span. A scanner that needs two-character
lookahead uses the same cursor and honors the gap and narrowing. Position
results and scan-error data use character positions.
Reuse the native gap text operations and interval lookup already used by
the regexp engine.

Use an ASCII view of inherited table entries and the owned char-table
walk for non-ASCII. Each view entry supplies the class, flags, and
matching character. Where a descriptor cons is exposed to Lisp, hold a
traced reference and read its live words, so a change via `setcar` or
`setcdr` remains observable. A cached decoded immediate entry needs the
char-table write epochs. Reuse the existing native slot walk for
non-ASCII, and defer legacy or compressed representations to Lisp if
the native walk cannot interpret them.

Read `syntax-table` text properties over intervals. Resolve an override
and the next boundary once per interval and reuse it until the cursor
crosses the boundary. In the backwards direction the lookup starts
immediately left of point. Clip intervals to the accessible bounds, even
for indirect buffers that share a text store. Preserve the reference
provider's treatment of overlays and foreign stores. If property lookup
is nil, bypass property discovery entirely. With lookup enabled, consult
the current root and propertization frontier without walking the buffer
before scanning the first character. An unsupported store, pending
callback, or ambiguous boundary declines before point, match data,
propertization, or any other Lisp-visible state is changed.

The scanner reads through to a local result. Each entry handles argument
validation, effective bounds, and result construction in the same order
as its reference. Commit a point write at most once after a successful
motion. Scanning entries return positions without excursions. For paths
whose error or callback ordering needs the reference, decline before any
write; the reference constructs the exact condition and data. The
`forward-sexp` and `backward-sexp` entries respect the public motion
hooks and any function-cell calls made by the current reference.

## Lifetime and invalidation

| Input | Read or invalidation |
|---|---|
| `syntax-table` | Resolve the live buffer-local or dynamically bound table on every entry. Table identity selects the view. |
| `modify-syntax-entry`, standard table, parents | Key inherited ASCII slots by table identity and both Lisp and native char-table write epochs. A default, slot, range, or parent write invalidates inherited slots, including through a standard-table ancestor. Read live mutable descriptors. |
| `parse-sexp-lookup-properties`, `syntax-propertize--done` | Read per entry. Recheck the frontier if a path invokes Lisp. Reuse an interval only for the current owner, property root or mutation tick, and accessible bounds. Edits, property writes, and changes to the propertizer invalidate interval observations. |
| `parse-sexp-ignore-comments`, `comment-end-can-be-escaped` | Read current bindings when initializing the parser. Neither changes the table descriptors. |
| `words-include-escapes`, `multibyte-syntax-as-symbol` | Read current bindings on each relevant call. Apply them after class lookup. |
| `inhibit-field-text-motion` | Read current binding for word motion. Use live field text properties and overlays when a field can constrain the result. |
| `find-word-boundary-function-table`, `char-script-table`, word combining and separating categories | Read the current table identities and query entries and category bindings live. If a later view caches either table's contents, include both write epochs. A callback runs through the reference from the original state. |

Native shortcuts validate the heap compaction epoch before using raw
heap words. Clear process-local shortcuts on dump restore. Keep a scanner's native pointers
within regions that cannot call Lisp or allocate Lisp objects. Cache
misses can prepare a new view only when the call commits, or rebuild a
read-only cursor view in scratch storage.

## Instruction budgets

These are warm ASCII design budgets in retired instructions, excluding
the common bytecode loop. The work for each non-ASCII character or
crossed property interval is charged to that character or interval.

| Part | Ir budget |
|---|---:|
| Bytecode entry, arity and live function-cell check | 70/call |
| Current buffer, table identity and epoch checks | 80/call |
| Gap cursor setup and narrowing | 65/call |
| Property eligibility, then interval transition | 50/call + 120/interval |
| ASCII syntax class and cursor step | 22/character |
| Non-ASCII decode and char-table walk | 110/character |
| Word or skip decision | 10/character |
| List/comment/string state update | 30/character |
| Point commit or scalar result | 45/call |
| Parse-state list construction | 600/call |
| Decline through the existing path | at most 300 added/call |

Land the accessor and view first, then skip, word, forward and backward
list scans, comment motion, and partial parsing. Keep each stamp and
each native row attributable to one group. Compare all existing
self-gate rows to an untouched local r180 control before landing a
runtime change. Use GNU goldens and guard-removal runs for the routes
that decline. Report the remaining self instructions before any
redesign if a group misses its target.
