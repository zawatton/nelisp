# Org parsing on r127

Study only, Linux x86-64. No merge. The Windows observation (89.9 s vs 1.25 s, one 1.1 s NL GC) is field data from the owner. No private file was used.

**The Japanese penalty did not reproduce on these journals.** Quadrupling the number of Japanese entries took 3.78× the busy time. Direct conversion helpers accounted for 0.17% at both ends. A faster character index would be a poor first bet here. The first thing to repeat on MinGW is the size sweep and sampling of long-distance cursor walks, with the same files and dump settings. Different long lines, inline objects, syntax and link settings, editing history, build options or PE code can change the result. This test cannot rule out a Windows or content-specific cliff.

On unchanged Japanese text a private snapshot plus copying reduced warm NL time from 16.70 to 2.02 seconds (8.28×). GNU took 0.86 seconds for a full parse. Both normalized trees matched. For a real reparse, work on calls and compilation **together**. No isolated category here explains an order of magnitude.

## Experiment

A deterministic UTF-8 journal has 3,000 top-level entries over 365 days. Each has a date, alternating TODO/DONE, tags, a property drawer, timestamp and Japanese prose. Every fifth adds a list, link, table and source block. The twin replaces each non-ASCII scalar with one ASCII x. This holds Org structure and character positions fixed, though word boundaries and byte distances change. Prefixes give the size sweep. A separate longer ASCII control matches bytes within 0.2%, with more work per file.

Each row starts a fresh process, inserts into a temporary buffer, enters Org mode, performs a full default parse, explicitly collects, then measures another full parse at point-min. No file I/O, mode setup, warm-up, validation or tree printing in the parse workload. Timing with the marker includes deleting one small file. Org itself binds the GC threshold to 1 GiB. All measured scale rows reported zero timed collections and the expected headline count. NL ran GNU bytecode for the parser. GNU 31.1 ran native Org functions, verified with subr-native-elisp-p. The supplied GNU build lacked libgccjit, so I built the 31.1 release with native compilation and explicitly loaded seven compiled libraries. This is a controlled native reference, not a reproduction of the owner's installation.

| Entries | Language | Chars | Bytes | NL wall s | GNU wall s | NL busy s | GNU busy s |
|---:|:---|---:|---:|---:|---:|---:|---:|
|750|JA|141530|261230|8.462|0.202|5.07|0.18|
|750|ASCII|141530|141530|6.848|0.192|4.95|0.17|
|1500|JA|284280|523680|17.387|0.388|10.49|0.35|
|1500|ASCII|284280|284280|11.881|0.724|9.94|0.64|
|3000|JA|570780|1049580|27.594|1.660|19.18|1.38|
|3000|ASCII|570780|570780|31.646|0.736|20.00|0.66|
|5515|ASCII|1051145|1051145|61.125|1.489|39.35|1.28|

Single observations, pinned to vCPU 3. High and variable hypervisor steal and concurrent work on other vCPUs make wall ratios noisy. Busy is a cross-check from /proc/stat user + nice + system ticks on that vCPU between marker observations (5 ms polling, 10 ms tick), including any other work scheduled there. It cannot correct frequency variation. In particular, avoid extrapolating from the anomalous short GNU rows. NL busy ms/entry was 6.76, 6.99, 6.39 for Japanese and 6.60, 6.63, 6.67 for ASCII. A recurring full-prefix scan dominating the parse would approach 16× for 4× entries. The equal-byte file with 84% more headings took 2.05× the Japanese busy time. The earlier 18× coordinator result uses a different fixture.

I repeated the entire sweep with the final driver, no cache, same row order. NL wall seconds were 5.273, 3.983, 7.647, 7.350, 46.304, 25.841, 47.916. Busy seconds were 3.56, 3.26, 6.55, 6.35, 17.44, 14.67, 26.41. GNU wall seconds were 0.207, 0.215, 0.419, 0.386, 0.886, 0.852, 1.688. This pass gives a modest JA premium at the largest size (19% busy), and 4.90× JA vs 4.50× ASCII busy for quadruple entries. Both series vary materially. There is no consistent Japanese-specific superlinear effect large enough to explain 70×. The largest JA wall observation spent about 29 seconds outside measured busy time. Do not infer a scaling exponent from it.

## Where the time went

One immutable NL executable, SHA-256 `1424f798716f5946c95aad52e561ec919ba2ec6a65456adc3b9e99d851195d6a`, source `d2e49e537e27915b5035ec220f70329f7c146d59`. Runtime dump SHA-256 `bdd0165252d65f06deadcf6abdb5f7f0047d3a42ca896c9686f2403513acc6d0`. The restored binary initially in target was a different revision and was rebuilt.

Separate warm parses with a randomized Linux ptrace sampler on the child. Percent of all sampled instruction pointers, exclusive, first matching bucket in groups.py. NL names include decoded nc_ID rows. Stack context uses up to eight more frame pointers. These estimate running-time shares, not counts of guest instructions or exact CPU cycles. Stops perturb timing (JA full 45.29 s under sampling). The profiler processes unstripped symbols by nearest address. Inlining, fused ops, generic helpers, library symbols and optimizations make boundaries approximate. In particular, a regexp calling a generic allocator charges allocation, and a call implemented inside an interpreter loop charges the VM. GNU has a smaller sample and much more inlined work in native Lisp bodies.

| Exclusive % | NL JA 750 | NL JA 3000 | NL ASCII 3000 | GNU JA 3000 |
|---|---:|---:|---:|---:|
|Samples|6055|29001|25567|895|
|Bytecode loop, frame and dedicated ops|19.24|19.90|20.12|1.68|
|FX and other interpreter helpers|10.73|9.67|9.97|0|
|Call, resolve, argv, apply, entry|23.30|21.68|23.22|11.84|
|Closure preparation, watches and invalidation|10.97|10.73|10.02|0|
|Bind, unwind, handlers and backtrace|2.81|2.43|2.52|3.91|
|Regexp and match data|7.63|7.67|7.49|39.44|
|Buffer, motion and markers|3.96|3.86|3.50|1.79|
|Text properties and intervals|1.57|1.67|1.66|1.56|
|Char/byte conversion|0.17|0.17|0|3.13|
|Allocation, cloning and root frames|3.88|6.47|5.47|5.36|
|GC helpers|0|0.01|0.01|0|
|Hash, symbol and global lookup|5.19|5.21|5.22|0|
|Other including native Lisp and list/string primitives|10.55|10.54|10.80|31.28|

Zero means no sample assigned there. GC helpers were three arena tests on NL JA, with no timed pause. GNU's large regexp fraction is of a much smaller total. Its top symbols included re_compile_pattern (139), re_iswctype (85), re_match_2_internal (57), Ffuncall (46) and plist_get (44). Only 15 samples in exec_byte_code. Native Org element functions contribute to the residual.

### Inside NL, Japanese 3000

* wf_bytecode_w_fast_run had 3,415 samples, wf_bytecode_execute_frame 864, wf_bytecode_w_memq_fast 591, wf_bytecode_vector_primitive 275. The fast loop already uses an indexed jump table. At +0x220 it loads the opcode into r14. Low-byte labels in this loop included CALL 1,052 (30.8% of this loop, 3.63% overall), stack-ref 211, constant 197, cdr 159, return 150, varref 150, eq 147, goto-if-nil 131, car 130, switch 82. These are time samples with the last loaded opcode, including fused work and possible stale register values, not dynamic execution frequencies. The CALL share overlaps the VM row.
* m5_fx_run_body 1,736, m5_fx_watch_spine 693, m5_fx_watch_shape 371, m5_fx_peek_body_in 318. Call-site costs include nc_call 304, m5_fx_call_subr_resolved 289, nl_directcall_id 268, nl_directcall_invoke_id 267, nl_n4_push_words 218, m5_fx_callout_resolve 210, nl_n4_apply_raw_w 161, m5_fx_apply_w 127, m5_fx_funcall_site_slow 107. Explicit bytecode varbind/unbind/unwind names accounted for 188. nl_alloc_bytes 616, nl_cons_alloc 329. Many small operations add up.
* nl_gb_substring 139, nl_gb_ffind 42, nl_gb_rfind 27, nl_gb_c2b 21. get-text-property had 72 samples and nelisp--motion-forward-line 53. The fast loop included 23 goto-char and 21 point labels. There was no separate char-after leaf sample. Fused operations remain in the VM bucket and some wrappers such as nelisp-goto-char (19) remain in other. In lisp/nelisp-cc-fx-call-primitives.el, nl_gb_c2b and nl_gb_b2c choose among endpoints, gap and a cached pair. Long alternating jumps could still evict that pair. bb646c6b5 reused the buffer cursor in anchored matches, c038118e2 added word skips. A repeatable cliff would justify recording distance histograms in nl_gb_fwd/bwd and nl_u8_cidx_byte_bounded before adding sparse checkpoints invalidated on edits. Conversion today has under 1.002× isolated upside here.
* m5_rx_run/scan/search together account for 510 (1.76%). Counting a regexp/match-data symbol anywhere in the truncated stack gives **25.54%** (7407/29001), 25.67% on ASCII. This second view includes generic VM and call overhead and must not be added to the table. It can miss deep frames and misattribute callers. Replacing the scanner alone leaves nearly all the cost.

### Which patterns and Lisp functions?

Separate timed wrappers, JA 750. Inclusive seconds around apply, excluding hash bookkeeping, within 24.51 s instrumented NL and 4.76 s instrumented GNU. Hook loading and teardown can add stray calls. Wrappers change routing and inhibit optimizations, especially native/direct calls. Generated link alternatives differed (GNU includes bbdb), so compare roles and verify actual output. Only this fixture is covered.

| Call / pattern (abbreviated) | NL calls | NL s | GNU s |
|---|---:|---:|---:|
|re-search-forward, org-element--object-regexp (markup and links)|3450|2.477|0.181|
|looking-at, headline stars and space|4950|0.655|0.067|
|re-search-forward, org-element-paragraph-separate|1050|0.517|0.423|
|looking-at, PROPERTIES through END|2252|0.385|0.058|
|looking-at, numbered property key/value captures|1500|0.332|0.064|
|looking-at, comment prefix|3452|0.257|—|
|looking-at, CLOSED/DEADLINE/SCHEDULED|3000|0.231|—|

NL totals were 35,104 looking-at (4.191 s), 7,800 re-search-forward (3.464 s), 9,001 string-match (0.366 s), one re-search-backward (0.003 s). The object alternation alone accounted for about 10% of this instrumented run. The full regexps print with the reproduction commands.

tools/dev/nl-prof.sh on JA 30 saw 36,158 wrapped calls. org-element-type 14,124 calls / 21 ms inclusive, org-element--deferred-resolve-force-rec 5,877 / 783 ms, org-element--properties-mapc 367 / 1,088 ms, org-element-property-raw 1,233 / 236 ms, point 2,970 / 45 ms and get-text-property 714 / 83 ms. Recursive and nested calls overlap. Its own calibration warned of disagreement (0.650 s unwrapped vs 3.282 s wrapped). Use the counts for choosing targets, never the wrapped percentages as exclusive shares. In org-element-ast.el the property walker calls the resolver even on trivial values and the resolver has nested catch/throw. Skipping deferred resolution wholesale changes the result.

## What already exists

* Design 08's shipped stack VM and speed gate concern a different comparison. The production GNU-bytecode path here is generated in scripts/nelisp-standalone-build.el. wf_bytecode_w_fast_run already has fusion, lean bindings, in-loop call/return and direct branches. Unsupported cases resume in wf_bytecode_execute_frame. Merely asking for threaded dispatch repeats existing work.
* 209's boxed ABI requires authenticated code, constants, helper identity, live roots and reconstructible manifests. Bounded CFG, primitive recipes and alias staging do not establish arbitrary vendor admission. 210's ELN shadow handlers and setjmp support include exact templates and frame-local refusals for local or unauthenticated indirect calls in protected regions. 212's staged generic CALL provider still needs re-entry, callee identity, exit, quit and collector proofs. These are different routes from generating FXIR rows.
* 215's bounded leaf inlining retains the logical call protocol. Bindings, closures and handlers defeat the simple case here. 224 found poor accumulator code shape on kernels and pursued register/code placement changes. Kernel Ir ratios do not transfer directly to this parse. 231 calls for costing guards and retaining observable frames, function cells and advice. In fact 892a8d568 already uses short Subr argv and caller-rooted arguments and removed a cache that increased GC work. 250's freestanding, ownership-checked static Linux target lacks the managed Lisp environment Org depends on.
* tools/ai/compall2-prof*.el and compall2-rank.py measure and rank dynamic calls. compall-gen.el captures names before loading helpers. The documented two-pass dynamic reader, boot rows, dump and baked pins operate on what was loaded. Its normal bytecode route looks for a unique source definition and compiles a probe closure. compall-gen--vendor-sources provides extra closure candidates only. Selection, pin and exclude lists, 10,000 printed IR characters, 2,000 rows, 675,000 estimated selection metadata bytes, the shared 4 MiB unit cap and compall2-unit.el's fit check matter. Dedicated alias and buffer-local providers require bytecode. The four lisp/nelisp-fxir-native-*data.el files contain no org-element- rows at this revision. Row matching checks IR and callees, with fallback for stale entries. This binary has 965 numeric nc_ symbols. Native compilation exists, but the normal runtime dump plus on-demand Org load does not natively compile the parser. These are observed scope limits, not assumptions about why maintainers stopped.

## Ranked experiments

Estimates are engineering hypotheses for one developer, excluding release qualification. For covered fraction p sped up k-fold, speedup is 1 / (1 - p + p/k). Overlapping rows below cannot be multiplied. Rank reflects benefit per effort for the stated workload, with the repeat-only case separated.

1. **Reuse a private tree for unchanged requests** (days for a restricted consumer, weeks for general invalidation). The study driver wraps the existing full parse and uses org-element-copy in org-element-ast.el. Nearly all work is avoidable on a hit except validation and materialization. If copying costs 15% of parsing, a hit gives 6.7×, but 80% hits give only 3.1× before extra miss costs. Start with an opt-in read-only consumer and explicit context lifetime. A public implementation needs dependencies for buffer/indirect edits, narrowing, text properties, options, link types, syntax, advice and deferred state. Avoid sharing mutable slots or retaining dead buffers. Trace the private graph, budget at least two live trees and measure peak RSS on Windows. No PE changes. Cold improvement 1× at best.
2. **Specialize hot call shapes** (2–4 weeks). Instrument m5_fx_prepared_hit_kind misses and m5_fx_watch_variant, then guard a stable closure shape and live function cell at m5_fx_callout_resolve and wf_bytecode_call. Reuse validated argv through nl_n4_push_words, specialize short proper apply tails and elide duplicate watch walks by mutation generation. Preserve rest-list escape, specbind order and wf_bytecode_unwind_step. Calls + closure checks + binding are 34.84%. Halving them yields 1.21×, ceiling 1.53×. Bound metadata per site. Guard aliases, fset, advice, throws and GC relocation. Revalidate Win64 register and shadow-space handling. First count misses on the property walker before adding cache state.
3. **Compile a selective Org call graph at bake time** (4–8 weeks for a vertical slice). Explicitly load Org before harvesting in a disposable dump. Start with org-element-type and property accessors, then the walker and resolver. Report accepted names, refusals and actual installed tiers. Extend compall-gen--fx-record and the GNU bytecode route where required. Use compall2-unit.el and bytecode fallback. Fuse verified leaf operations and direct guarded calls across the hot region. Handwritten speed-only handlers would violate AGENTS.md and duplicate GNU semantics. Prefer lowering the actual definitions. At 4× on the 29.57% VM share alone expect 1.28×. Including the entire call/closure/bind share gives 1.93× at 4× and 2.81× at infinity, an aggressive envelope. Check handler landings, safepoint maps, deoptimization, source/version identity, PE relocations, image growth and instruction cache. Include first-load time separately.
4. **Specialize the object search plan** (2–3 weeks). Record native declines, window retries and candidate density at nlre--nat-bsearch-cls, nlre--nat-forward-text and nlre--nat-looking-at-program in lisp/nelisp-stdlib-regexp.el. Start with a mandatory-prefix or first-class prefilter feeding m5_rx_scan and the original matcher. Bound any DFA cache and retain the existing capture/backreference engine. Halving the 7.67% exclusive bucket yields 1.04×. Halving even the 25.54% stack view yields 1.15×. Respect match data, case tables, syntax boundaries, Unicode, limits, quit and failed searches. Root cached subjects, invalidate after edits and avoid PE-specific executable memory. Compiling every pattern again is unlikely to help.
5. **Extend VM fusion only after counting transitions** (2–4 weeks). Trace unfused stack-ref/constant, accessor, branch and call sequences in wf_bytecode_w_fast_run. Lower the highest-cost proven pair and keep exact resume PC, operand depth, error identity and rooted live values. Preserve handler boundaries and backward-branch polling. Even halving the entire 11.78% fast loop gives 1.06×, ceiling 1.13×. The existing loop spans about 69 KiB, so code growth, Win64 register pressure and instruction-cache misses can erase wins.

**What could deliver 5–10× on new content?** At infinite local speed the required coverages are 80% and 90%. Even 10× local acceleration requires 88.9% coverage for 5×. A credible research target is end-to-end native regions spanning VM, call protocol, specialized primitives, regexp setup and allocation (90% at 10× gives 5.26×). That would require eliminating work such as repeated property traversal and temporary materialization as well as code generation. Measure actual regional coverage and side exits first. This profile provides no evidence for a stand-alone 5× fresh-parse patch.

## Prototype, not for merge

**The unchanged-buffer copy is 8.28× faster on the Japanese repeat series.** This includes validation and restoring parents. It does not accelerate a miss, the first parse, agenda or a Windows session. The experiment uses an explicit caller contract and never changes the vendor entry point. `study-seed` privately retains the full warm-up tree. `study-reuse` checks buffer identity, modification tick and restriction, reparses on a miss, then returns a recursive copy with ordinary child parents restored. The first attempted copy passed normalized comparison but failed a parent identity assertion on both engines. Org 31.1's org-element-copy clears those links for ordinary children. The final version includes study-reparent.

| 3000 entries | NL fresh parse, warm s | NL hit s | Ratio | GNU full native s | NL / GNU before → hit |
|---|---:|---:|---:|---:|---:|
| Japanese, repeat series |16.698|2.016|8.28×|0.864|19.34× → 2.33×|
| ASCII |15.707|1.869|8.40×|0.811|19.38× → 2.31×|

Ratios of median wall times. Alternate full and copy from the same private seed in one process after warm-up. Collect outside each interval. GNU always runs the full parser. No in-interval GC reported. The following lists give raw seconds in order.

* JA three pairs (16.482, 1.937), (16.698, 2.016), (18.172, 2.042). Busy pairs (14.19, 1.64), (14.34, 1.73), (14.75, 1.69). The initial high-steal JA pairs were (66.787, 4.971), (22.761, 1.689), busy (23.28, 1.90), (14.05, 1.51). I repeated JA because the full times differed nearly threefold. Including all five pairs gives 18.172 / 2.016 = 9.01×.
* ASCII (15.487, 1.873), (15.928, 1.866), busy (12.92, 1.62), (13.32, 1.58).
* GNU JA 0.907, 0.867, 0.838, 0.860. GNU ASCII 0.833, 0.820, 0.801, 0.738. GNU was measured separately. Compare the wide spread of wall times across runs before using any ratio as a forecast.

The separate tree-writing processes measured hits of 9.23 s JA and 10.00 s ASCII on vCPU 2 with no paired controls. They are excluded from the vCPU 3 timing comparison.

The cache is intentionally restricted to an unchanged parser environment. The tick and restriction alone cannot certify arbitrary Org behavior. The test checks distinct roots and headline nodes, a child parent, invalidation after inserting a heading and narrowing. It does not prove independence of all nested property values, user hooks, text decorations, markers or hidden side effects. org-element-copy can share mutable values and strip plain-text properties. A production miss returning a copy also pays more than a direct parse. With the measured 0.121 copy fraction and copying even on a miss, average cost is roughly 1 - hit_rate + 0.121 parses. Getting 5× requires about 92% hits. A 10× target would need cheaper materialization.

For parity, tree.el walks the root header followed by every top-level subtree, preserving order, nested content, strings and positions. It removes :parent and :buffer properties, nulls standard array slots 17 and 14 (18-slot layout in org-element-ast.el), and replaces buffer objects with nil. No sorting, renumbering or text normalization. GNU full parse versus final NL cache hit, compared as UTF-8 bytes outside timing.

* JA 5,887,289 bytes, SHA-256 `d17fce5fbd53b96b84c564ee06290f125ead919f97fccdb8f1c1a724e75cae19`.
* ASCII 5,354,489 bytes, SHA-256 `67179554ce664dc543253fad4d67f2bd5661065084c0ac4d1c15b6e01eb72be7`.

## Reproduction

Repository root, Debian 13, Python 3 with pyelftools, binutils and GNU 31.1. Use an outer timeout on **each** block, including builds. The shell below reads its commands through stdin. No fork-only worker pool. The sample reader attaches only to its own exec'd child. Unset MARK, REUSE, TREE, STACK, RUNS, PAIR and HOOK before starting.

```bash
ulimit -v 8388608
timeout 5400 bash -e <<'SH'
source ../nelisp-toolchain/activate.sh
git rev-parse HEAD
make standalone-reader
python3 - ../nelisp-toolchain/emacs-31.1/share/emacs/31.1/lisp <<'PY'
import gzip, pathlib, shutil, sys
v=pathlib.Path("vendor/emacs-lisp")
g=pathlib.Path(sys.argv[1])
for f in v.rglob("*.el"):
    base=g/f.relative_to(v)
    gz=base.with_suffix(".el.gz")
    code=base.with_suffix(".elc")
    dest=f.with_suffix(".elc")
    if not dest.exists() and code.exists() and gz.exists() and gzip.decompress(gz.read_bytes())==f.read_bytes():
        shutil.copyfile(code,dest)
PY
make -f mk/emacs-lib.mk bake-runtime-dump
sha256sum target/nelisp build/nemacs-runtime.dump
SH
```

Build on the base before committing changes (the build includes git identity). In this workspace I also ran `make -f mk/emacs-lib.mk nemacs-gui-elc` and `make -f mk/emacs-lib.mk build/nemacs-bootstrap.el` before staging the 1,324 matching ignored companions, reran the latter afterwards, and resumed make standalone-reader after a 1,800 s timeout. The second link reported unchanged binary. No tracked vendor changes.

For GNU, use the same release tree (a360712c9d272d950d8d8255ef74570f7e90b7d9) at /tmp/gnu with dependencies on the compiler and loader paths (libgccjit 14.2.0-19 here). The supplied non-native installation supplies the matching standard Lisp load path. The following consolidates the build and explicitly loads the native units. I resumed make with the src target after timeout and restarted the Org compilation with the finished executable after bootstrap-emacs crashed compiling org.el. The first four completed ELNs were produced with bootstrap-emacs. The explicit load can warn about org-loaddefs next to org.el. The parser was required before loading the ELNs and the output check below is independent of that warning.

```bash
ulimit -v 8388608
timeout 7200 bash -e <<'SH'
cd /tmp/gnu
./autogen.sh autoconf
./configure --prefix=/tmp/native --without-x --with-native-compilation --without-sound --without-dbus --without-tree-sitter --without-gpm --with-sqlite3 --with-gnutls
make -j2
mkdir -p /tmp/native-org
export HOME=/tmp/native-org
export EMACSLOADPATH=/workspace/nelisp-toolchain/emacs-31.1/share/emacs/31.1/lisp:
cat >/tmp/native.el <<'EL'
;;; -*- lexical-binding: t; -*-
(require 'org)
(require 'org-element)
(dolist (f '("org-element-ast" "org-element" "org-list" "org-macs" "org" "org-table" "ol"))
  (native-elisp-load (concat "/tmp/native-org/" f ".eln")))
(unless (subr-native-elisp-p (symbol-function 'org-element-parse-buffer)) (error "Missing native parser"))
EL
src/emacs -Q --batch --eval "(progn (require 'comp) (require 'org) (require 'org-element)
  (dolist (f '(org-element-ast org-element org-list org-macs org org-table ol))
    (native-compile (format \"/tmp/gnu/lisp/org/%s.el\" f) (format \"/tmp/native-org/%s.eln\" f))))"
cat >/tmp/gnu-run <<'RUN'
#!/bin/bash
export HOME=/tmp/native-org
export EMACSLOADPATH=/workspace/nelisp-toolchain/emacs-31.1/share/emacs/31.1/lisp:
exec /tmp/gnu/src/emacs -Q --batch -l /tmp/native.el "$@"
RUN
chmod +x /tmp/gnu-run
SH
```

For exact baseline harness use commit 5c20e367f. The prototype adds an optional branch inside the timer. All script arguments below assume the checkout root. Use a fresh /tmp/orgfast. Profiles ran on other vCPUs during portions of the size series.

```bash
ulimit -v 8388608
timeout 7200 bash -e <<'SH'
source ../nelisp-toolchain/activate.sh
d=tools/orgfast
LC_ALL=C python3 $d/generate.py /tmp/orgfast
cp $d/{patterns,tree}.el /tmp/orgfast/
emacs -Q --batch -f batch-byte-compile /tmp/orgfast/{patterns,tree}.el
for engine in /tmp/gnu-run nl; do
  python3 $d/series.py "$engine" ja750 en750 ja1500 en1500 ja3000 en3000 en5515
done
nm -n target/nelisp >/tmp/nm
objdump -d -Mintel --start-address=0x7252a0 --stop-address=0x7252b5 target/nelisp
for row in ja750 ja3000 en3000; do
  taskset -c 4 bash $d/profile.sh nl "$row" /tmp/"$row"
  python3 $d/ops.py /tmp/nm </tmp/"$row".pc >/tmp/"$row".st
  python3 $d/groups.py </tmp/"$row".st
done
taskset -c 3 bash $d/profile.sh /tmp/gnu-run ja3000 /tmp/gp
python3 $d/groups.py </tmp/gp.counts
for engine in nl /tmp/gnu-run; do
  HOOK=/tmp/orgfast/patterns.elc taskset -c 2 bash $d/run.sh "$engine" ja750 | sort -k2nr
done
JOURNAL=/tmp/orgfast/ja30.org bash tools/dev/nl-prof.sh $d/form.el --setup $d/setup.el --cpus 2 --runs 1 --warmup 1 --prefix org-element- --functions looking-at re-search-forward string-match char-after goto-char point get-text-property --top 25
SH
```

Check the address and r14 assignment again if rebuilding. The fast-loop interval here was 0x725080 through 0x7363ff. ops.py uses this build's offset and register convention. The scripts print counts and method inputs, not deterministic sample totals.

### Repeat and verify the prototype

```bash
ulimit -v 8388608
timeout 5400 bash -e <<'SH'
source ../nelisp-toolchain/activate.sh
d=tools/orgfast
RUNS=4 PAIR=1 REUSE=$PWD/$d/reuse.el python3 $d/series.py nl ja3000 en3000
RUNS=4 PAIR=1 python3 $d/series.py /tmp/gnu-run ja3000 en3000
RUNS=6 PAIR=1 REUSE=$PWD/$d/reuse.el python3 $d/series.py nl ja3000
target/nelisp --cold-load-from build/nemacs-runtime.dump --eval "(progn (nemacs-runtime-dump-reinit) (load \"$PWD/$d/check.el\" nil t t))"
/tmp/gnu-run -l $d/check.el
for f in ja3000 en3000; do
  RUNS=0 TREE=/tmp/gnu-$f HOOK=/tmp/orgfast/tree.elc taskset -c 1 bash $d/run.sh /tmp/gnu-run "$f"
  REUSE=$PWD/$d/reuse.el HOOK=/tmp/orgfast/tree.elc TREE=/tmp/final-$f taskset -c 2 bash $d/run.sh nl "$f"
  cmp /tmp/final-$f /tmp/gnu-$f
  sha256sum /tmp/final-$f
done
SH
```
