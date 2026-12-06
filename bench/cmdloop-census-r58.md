# Command-loop census at r58

Baseline `5ba1637bce82c268bfda7ce3120220d0d6199262`. Plain input is `a`.
Prefixed input is `C-c a`, bound to the same `self-insert-command` in
a sparse local map. A prefixed iteration counts one command and two
input events. The driver checks that each 1,000-command macro inserts
exactly 1,000 copies of `a`.

## What the rows measure

The same GNU 31.1 byte-compiled driver runs on both runtimes with CPU
affinity fixed to CPU 4 on the AMD EPYC 7763 host. Macro rows include
the command loop. Isolated rows include the Lisp driver and elapsed
wall time. `read-event` consumes the first unread event each time.
`read-sequence` includes all reads, key recording, translation, and
any binding lookups performed inside the reader. `undo-boundary`
includes a preceding insert so the undo list has a new change.
`insert-control` measures the insert by itself. Empty-hook and
single-callback rows use dynamic hook bindings. The macro rows with
default hooks retain runtime startup settings. The other macro rows
bind both hooks to nil and inhibit messages. Inclusive timings overlap.

GNU executes several steps inside C. The driver can time public API
calls alongside NeLisp, while isolated NeLisp translation,
interactive-spec construction, and finish helpers have no GNU API
counterpart. The optional Lisp call trace wraps definitions and reports
inclusive time and call counts. The wrappers add allocation and timing
overhead. Native calls that bypass a redefined Lisp symbol are absent
from the trace counts.

## Dispatch paths at the baseline

- `emacs-command-loop--read-keys-vec` looks up the accumulated vector
  after each event. `emacs-command-loop--translate-keys` looks in
  `key-translation-map`, resolves the binding again, and consults the
  two remaining maps for an unbound sequence. The macro runner then
  calls public `key-binding` before the pre-command hook.
  [Reader and translation](../packages/emacs-lib-core/src/emacs-command-loop.el#L2744)
  [Macro runner](../packages/emacs-lib-core/src/emacs-cc-macros-1.el#L35)
- The reader and translator use `emacs-keymap-key-binding` directly.
  The public API can have a different provider. Reusing the final
  result for macro dispatch requires preserving the public lookup's
  remapping, default-binding, position, and filter behavior.
  [Public key-binding provider](../packages/emacs-lib-core/src/emacs-keymap-builtins.el#L717)
- Macro completion writes `last-command` and runs a composition check,
  including a potential beginning-of-line scan. The ordinary
  `emacs-command-loop-step` path instead calls the undo-before helper
  and promotes command variables via `emacs-command-loop-mark-command-finished`.
  [Macro completion](../packages/emacs-lib-core/src/emacs-cc-macros-1.el#L13)
  [Ordinary loop](../packages/emacs-lib-core/src/emacs-command-loop.el#L3171)
- Live XCB selects the pure-buffer dispatch planner or the ordinary
  shared loop. A GUI-frame macro still uses macro dispatch. The ordinary
  shared loop at this revision reads a raw sequence and does a separate
  lookup. The pure-buffer XCB path reads one event and feeds a prefix
  plan through `emacs-keymap-menu-binding`.
  [XCB command dispatch](../packages/nelisp-gui-xcb/src/nelisp-gui-frontend.el#L781)
- The keymap owner has the active-map construction and position wrapper
  and the underlying sparse lookup. The text property owner has the
  inherited insertion called from `self-insert-command`. The active
  map list can change when a minor-mode variable or local map changes
  between events.
  [Active maps](../packages/emacs-lib-core/src/emacs-keymap.el#L1147)
  [Lookup](../packages/emacs-lib-core/src/emacs-keymap-builtins.el#L566)
  [Self-insert](../packages/emacs-lib-core/src/emacs-edit-builtins.el#L236)

## Batch echo

GNU 31.1 with `-Q --batch` emits zero stderr bytes for three ordinary
macro inserts. Explicit `(message "")`, explicit `(tooltip-hide)`,
and each invocation of a manually installed `tooltip-hide` hook emit
one LF. In r58 the compatibility bridge installs `tooltip-hide` on the
default pre-command hook. Its non-graphical branch calls `(message "")`
and the shared message implementation writes an empty batch stderr
line. The compatibility difference is the default batch hook behavior.
[Hook installation](../packages/emacs-lib-core/src/emacs-command-loop-builtins.el#L501)
[Batch message writer](../packages/emacs-lib-core/src/emacs-special-buffers.el#L320)

## Batch results

Median microseconds across five fresh processes per runtime. Both macro
variants use 1,000 commands. The plain and prefix columns below use
empty hooks unless the row names default hooks. The NeLisp batch image
was baked with the r58 standalone binary linked statically and the
repository batch bootstrap. Each process completed and checked the buffer.

| Operation | NeLisp plain | GNU plain | NeLisp prefix | GNU prefix |
| --- | ---: | ---: | ---: | ---: |
| Macro, default hooks | 1,410.72 | 13.82 | 1,424.08 | 17.87 |
| Macro, empty hooks | 1,167.48 | 13.56 | 1,392.79 | 17.56 |
| driver | 0.12 | 0.05 | 0.12 | 0.03 |
| read-event | 7.07 | 0.10 | 5.05 | 0.10 |
| read-sequence | 559.87 | 5.22 | 673.69 | 9.36 |
| key-binding | 114.79 | 2.06 | 127.15 | 3.17 |
| active-maps | 89.38 | 0.36 | 99.60 | 0.38 |
| command-execute-p | 35.12 | 0.53 | 45.11 | 0.54 |
| call-interactively-p | 28.46 | 0.31 | 37.78 | 0.34 |
| call-interactively-noargs | 13.75 | 0.26 | 18.91 | 0.23 |
| self-insert | 192.55 | 0.86 | 263.67 | 0.85 |
| command-execute-insert | 345.82 | 2.45 | 394.84 | 2.19 |
| call-interactively-insert | 324.10 | 2.03 | 396.87 | 1.99 |
| undo-boundary | 134.12 | 0.45 | 147.12 | 0.46 |
| insert-control | 117.45 | 0.38 | 129.83 | 0.38 |
| pre-command-hook | 0.63 | 0.05 | 0.65 | 0.05 |
| post-command-hook | 0.60 | 0.05 | 0.60 | 0.05 |
| pre-command-singleton | 1.52 | 0.07 | 1.57 | 0.07 |
| post-command-singleton | 1.52 | 0.07 | 1.54 | 0.07 |
| command-variable-writes | 0.17 | 0.07 | 0.17 | 0.07 |
| read-keys | 158.53 | — | 395.36 | — |
| translate | 306.48 | — | 350.23 | — |
| key-translation-lookup | 161.02 | — | 200.40 | — |
| build-args-p | 4.60 | — | 5.93 | — |
| set-this-command | 0.48 | — | 0.48 | — |
| record-key | 5.50 | — | 7.47 | — |
| clear-keys | 0.21 | — | 0.21 | — |
| undo-before-command | 31.21 | — | 28.82 | — |
| mark-finished | 0.84 | — | 0.88 | — |
| finish-composition | 45.51 | — | 45.05 | — |

The trace counted three active-map resolutions per plain command and
four per prefixed command. For each command, one resolution ran in the
translation helper and one through public `key-binding` in the macro.
The prefixed command added one reader lookup and one key-recording call.
Three plain macro keys produced three LF bytes on stderr with the
default `(tooltip-hide)` pre-hook, and zero with the pre-hook bound to nil.

The r57 measurements provide the same ordering of bottlenecks. The r58
batch image and this fixture produced higher absolute costs. The plain
`"p"` command took about 28 µs in public `call-interactively` and its
isolated argument builder took about 5 µs. The instrumented macro
invoked public `call-interactively`, with two interactive-form reads
per command plus trace setup. Its time outside the self-insert body was
about 112 µs per command with wrappers installed. The wrapped argument
builder accounted for about 21 µs of that inclusive difference. Form
lookup, the interactive apply bridge, bookkeeping, and the wrappers
share the residual. The isolated self-insert and interactive rows use
different dispatch and undo state, so their difference cannot assign
the reported extra 40 µs to a single operation. The macro trace called
`undo-auto-amalgamate` once per command and made zero Lisp
`undo-boundary` calls. The ordinary-loop undo helper is measured
separately.

## Xvfb

The GNU 31.1 X11 build ran both fixture macros on an Xvfb frame.
One run measured 57 µs per plain command and 38 µs per prefixed
command with default hooks while other builds were active. For live SKK
input, timestamping between the pre- and post-command hooks put the
warm letter commands at roughly 81–190 µs. The first letter took
994 µs and the first dictionary conversion took about 45 ms. The test
used the repository's public dictionary fixture, upstream ddskk
`e8bf68b27021c29781dbfa6a8ef7b770565bdb5b`, and Evil
`76e094309f615594ced89afa7b32c2051715b402`.

The r58 GUI image builder failed during bootstrap with
`Unknown specializer nil`. Loading the XCB modules separately over the
batch image reached foreign initialization, where the static build
failed to resolve `dlsym`. NeLisp GUI-frame and live SKK timings,
including the reported 4–13 ms range, remain unverified.

## Reproduction

Compile `bench/cmdloop-census.el` with
`emacs -Q --batch -f batch-byte-compile`. Run it with
`taskset -c 4 emacs -Q --batch -l bench/cmdloop-census.elc -f cmdloop-census-run`.
For NeLisp, build the standalone reader and bootstrap bundle and bake
the batch image using `tools/dev/nemacs-runtime-dump.py`. Start the
reader pinned to the same CPU with `--cold-load-from build/nemacs-runtime.dump`.
Call `nemacs-runtime-dump-reinit`, load the same `.elc`, and invoke
`cmdloop-census-run`. Capture stdout and stderr separately. Set
`CMDLOOP_CENSUS_TRACE=default` or `no-pre` to count stderr LF bytes or
`CMDLOOP_CENSUS_TRACE=calls CMDLOOP_CENSUS_N=300` to count calls on
the same paths. Set `CMDLOOP_CENSUS_GRAPHICAL=1` with an X11 build and
run without `--batch` to require a graphical frame.

The source check reported existing r58 failures in compile,
partial-inventory, and unsafe-inventory. Its mutation gate was
interrupted so the baseline tree and binary could be used for image
bakes. The gate restored its injected source change. This census
changes only the report and its benchmark driver.

## After the command-loop and batch-message changes

The after build uses Lisp from `55eb976b3`. Five fresh-process trials
ran GNU 31.1, r58, and the after image in sequence on CPU 4 with the
same byte-compiled driver. The r58 and after images used the same
static reader executable. The figures below are medians in
microseconds per command, including both input events in each
`C-c a` command. These new paired r58 measurements used the same
campaign as the after figures.

| Hooks | Key sequence | r58 | After | GNU 31.1 | Change from r58 |
| --- | --- | ---: | ---: | ---: | ---: |
| Default | `a` | 1,375.04 | 679.21 | 13.83 | -50.6% |
| Default | `C-c a` | 1,475.69 | 803.91 | 17.24 | -45.5% |
| Empty | `a` | 1,173.16 | 631.67 | 13.30 | -46.2% |
| Empty | `C-c a` | 1,375.28 | 785.56 | 17.01 | -42.9% |

### Per-stage timing after the change

These isolated rows are inclusive and overlap. The event row consumes
one queued event. The merged reader includes lookup and translation.
The translation row with a known binding uses active maps prepared
outside the timer and includes checking the three maps. GNU times
are available for the corresponding public calls.

| Operation | After plain | GNU plain | After prefix | GNU prefix |
| --- | ---: | ---: | ---: | ---: |
| Read one event | 6.92 | 0.11 | 4.95 | 0.10 |
| Read key sequence vector | 187.22 | 4.86 | 383.43 | 8.44 |
| Merged key reader | 188.98 | — | 400.42 | — |
| Translation with binding supplied | 22.73 | — | 45.21 | — |
| Translation wrapper, including a binding lookup | 152.84 | — | 172.17 | — |
| Direct lookup in key-translation-map | 153.72 | — | 154.75 | — |
| Public key-binding | 103.21 | 2.07 | 102.65 | 3.10 |
| Current active maps | 86.41 | 0.37 | 82.54 | 0.38 |
| Record event plus clear keys | 5.19 | — | 5.02 | — |
| Clear keys | 0.20 | — | 0.20 | — |
| Command execute, `p` | 16.04 | 0.53 | 15.70 | 0.52 |
| Call interactively, `p` | 13.56 | 0.31 | 12.94 | 0.34 |
| Call interactively, no arguments | 10.58 | 0.20 | 9.47 | 0.20 |
| Build arguments, `p` | 1.73 | — | 1.83 | — |
| Self-insert body | 181.61 | 0.83 | 199.68 | 0.84 |
| Command execute, self-insert | 217.80 | 2.47 | 239.01 | 2.18 |
| Call interactively, self-insert | 214.41 | 1.88 | 292.13 | 2.07 |
| Pre-command hook, empty | 0.89 | 0.07 | 0.63 | 0.05 |
| Post-command hook, empty | 0.62 | 0.05 | 0.61 | 0.05 |
| Pre-command hook, one callback | 1.66 | 0.07 | 1.67 | 0.07 |
| Post-command hook, one callback | 1.77 | 0.07 | 1.55 | 0.07 |
| Insert plus undo boundary | 156.87 | 0.46 | 161.34 | 0.44 |
| Insert control | 124.73 | 0.38 | 141.89 | 0.38 |
| Undo-before-command helper | 22.48 | — | 21.89 | — |
| Direct command variable writes | 0.23 | 0.07 | 0.20 | 0.07 |
| Set this-command helper | 0.48 | — | 0.47 | — |
| Finish command bookkeeping | 0.81 | — | 0.80 | — |
| Finish macro composition | 39.27 | — | 41.88 | — |

The default-hook trace ran 300 commands per shape with Lisp wrappers.
Call counts are exact for calls through the named definitions, and
inclusive times include wrapper overhead.

| Traced operation | Plain calls | Prefix calls | Plain µs/command | Prefix µs/command |
| --- | ---: | ---: | ---: | ---: |
| Read event | 300 | 600 | 11.27 | 27.99 |
| Record event | 300 | 600 | 17.16 | 41.84 |
| Find active maps | 300 | 600 | 165.84 | 286.56 |
| Resolve a binding in active maps | 300 | 600 | 24.27 | 56.19 |
| Translate current event | 300 | 600 | 34.70 | 105.59 |
| Command execute | 300 | 300 | 417.60 | 440.68 |
| Call interactively | 300 | 300 | 403.84 | 420.32 |
| Build interactive arguments | 300 | 300 | 8.15 | 40.05 |
| Self-insert | 300 | 300 | 342.93 | 328.73 |
| Tooltip pre-command callback | 300 | 300 | 82.17 | 75.99 |
| Message | 300 | 300 | 47.25 | 39.42 |
| Finish macro composition | 300 | 300 | 85.39 | 78.69 |

### Batch message contract

All registered pre-command callbacks run during macro dispatch. The
default NeLisp trace still calls `tooltip-hide` and `message` once per
command, with zero stderr bytes for three inserts. The batch-message
par row checks the return values against GNU and rejects writes of an
empty line through NeLisp's stderr writer. The only NeLisp stderr line
in that row is the nonempty control message.

Explicit `(message "")` and `(message "%s" "")` each emit one LF on
both GNU 31.1 builds tested here. The requested NeLisp batch behavior
suppresses those two empty strings and preserves the nonempty control.
GNU's default batch macro emits no stderr because it does not install
the tooltip pre-command callback.
