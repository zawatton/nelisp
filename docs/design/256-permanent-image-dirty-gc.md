# Permanent image tracing from dirty-page summaries

Status: DESIGN FOR REVIEW, imgdirty1 Stage 2, 2026-12-16.
No collector implementation or default change is claimed by this note.
Provider protocol and Stage 1 acceptance are in [255](255-native-signal-handlers.md).
The baseline source is `origin/lane/speed-base-r147` plus the committed sighand1
facility, merged as e82768b40. The owner requires a default-off prototype and
full-mark shadow comparison before considering a default change.

## Review disposition before Stage 3

The supplied lane review addendum (imgdirty1-next-addendum.md, 2026-12-16) is an input to
this design. Its reachability objection is a correctness requirement: **a
dirty page is not a reachable owner**. Neither dirty pages nor cached targets
are roots. A state is replayed only when the current root traversal reaches
its owner in the appropriate scanner role. The implementation must demonstrate
two collections without a store (live owner's runtime child survives), root
loss (dead owner's child is absent from the precise mark set), image/runtime
cycles, replacement of a sole edge, and weak fixed-point activation. Scrub
conservative temporary roots when testing root loss; compare actual mark sets
before sweep rather than inferring liveness from allocator address reuse.

Deletion replaces the complete outgoing edge list, and relocation invalidates
the whole generation. Never preserve an address-only target across a heap move
or retain an old edge by appending newly decoded records. Unsupported object
roles, incomplete overlap metadata or an unknown write interval invalidate the
cache and select full tracing before sweep.

All writers must remain parked across snapshot, decoding, marking, collector
writes and re-arm. The single-mutator GC lock alone is insufficient evidence
that foreign writers are parked. Until that handshake is proved, any active
foreign writer selects full tracing. Stack, root snapshot and metadata pages
must be disjoint from registered image extents. PAGEMAP_SCAN reports any store,
including non-pointer stores; a dirty report cannot itself identify an edge.

Before measuring the prototype, reproduce the full-trace fresh and edits-1
phases against GNU's typed mark-stack batching (the supplied review cites
`alloc.c:6482-6489,6619-6659`). Record dispatch and image traversal costs
separately; these line references describe the review's source, not a claim
that a particular installed GNU revision has those line numbers. Default-off
measurements and the exact tier check from the supplied shared/tier-rule.md
remain required. These two supplied artifacts live outside this repository.

## Permanent storage and semantic reachability

An allocated image object is never freed or moved by ordinary collection.
The permanent region is the valid object starts and extents described by
`nl_boot_build`, `nl_boot_start_p` and `nl_boot_owner`, not every address below
a watermark. Preserve the start bitmap, hole map, image strings and multiple
image extents. Never interpret a hole, raw padding or an interior address as
an independently allocated image object.

Permanence does **not** make every image object a strong root. In this runtime,
image mark bits also describe traversal and weak-key reachability. Making every
image key unconditionally live changes weak semantics; marking every cached
image-to-runtime target retains objects whose image owner is unreachable.
That also prevents exact comparison with today's full marker. Therefore:

* All valid image objects are implicitly allocated/live for reclamation only.
* Retain an image **semantic reachability** bitmap, cleared every collection.
  It is distinct from the dirty-page bitmap and from permanent allocation.
* Reachable image-to-image edges need no reclamation marking, but their cached
  graph must still propagate semantic reachability. A clean page does not
  imply that its objects are reached in this collection.
* Replay an image-to-runtime edge only when its source traversal state is
  reached. Do not install the entire per-page runtime-target list as roots.

This choice preserves the existing weak behavior and disappearing-root
behavior. It still visits cached graph edges, without re-reading clean image
object bodies. That cost must appear in the phase measurements; the r146
image-mark fraction is a ceiling, not a promise of an equivalent saving.

## Cache layout and size

### Collector provider adapter (prerequisite only)

`lisp/nelisp-image-dirty-source.el` supplies raw-i64 DSL functions for the
general native compiler, using existing clause-3 OS/memory primitives. It
installs no reader native or GC hook and is not loaded on default startup.
The caller owns a zeroed, aligned 128-byte unmanaged control block, disjoint
from the tracked extent. Its exact layout is documented alongside the source.
Only setup uses mmap; epoch, snapshot and iterator operations make no Lisp
allocations. Open/close owns descriptors and auxiliary mappings, never the
tracked image mapping. Shared `nelisp-pagemap-uapi.el` macros keep validation
and layout identical to the public allocating provider.

With every writer parked, `id_pm_rotate(pm,snapshot,capacity)` ends the epoch,
copies the bitmap into independent unmanaged storage, then begins the next
epoch before returning. Snapshot storage must not overlap the tracked extent,
control, bitmap or ioctl mapping. Negative status requires full tracing;
return 1 means all-dirty fallback and supplies an all-ones snapshot. Collector
writes after return belong to the new epoch. Fork discards inherited descriptor
copies and selects all-dirty without querying the parent's pagemap. Foreign
TIDs are refused before touching resources.

The unsafe inventory counts 133 primitive forms in this backquoted compiler
input as unquoted calls. This new raw-memory owner is classified and pinned
for landing review, without raising aggregate baselines. Clause 3 justifies
the fd/mapping lifecycle syscalls, owner pid/tid queries, UFFD ioctl setup and
result loads, bitmap updates/iteration and raw snapshot copying. These require
OS buffers and unmanaged memory; they introduce no new reader primitives.

Run `python3 test/nelisp-image-dirty-adapter-test.py --cpu 1`. This separately
compiles the worker and exercises actual raw/native/bulk/kernel stores, 600
fragmented regions, rotation, bounds, fork, foreign-TID refusal, scan failure
and cleanup. With `--negative-control`, dropped real dirty bits must cause
nonzero exit on the same raw snapshot assertion. Evidence stays in `.lane-tmp`.
This acceptance is not Stage 3 GC verification: reached-owner state replay,
frozen roots, independent full-marker comparison and the switches below are
not installed by the adapter.

Keep collector caches, replay state and collector-side control outside the
managed heap and image. They must not be found by ordinary precise or
conservative root walks, serialized, or counted as independently rooted Lisp
objects. Addresses held by the cache are used only by the explicit replay
algorithm.

The Stage 1 public facade has a Lisp plist and bool-vector. The collector must
not invoke that allocating Lisp interface recursively during GC. Before the
prototype is enabled, setup must transfer resource ownership to unmanaged
descriptor/control buffers and a raw dirty bitmap. Compile a no-allocation
scan worker from Lisp with the general native compiler; it returns status and
negative errno rather than allocating conditions, lists or errors in GC.
Share the UAPI layout/scan validation with the public provider, and run the
same store/lifecycle/failure corpus against this collector adapter before using
it in marking. A retained facade is an ordinary small program root with no
cached target edges; it must not independently close transferred resources.
Only the explicit owner closes descriptors and mappings, never a GC finalizer.

For a logical image envelope [lo,hi), B = hi-lo and
P = ceil(hi/4096)-floor(lo/4096), with R cached traversal states, E cached
edges and X page/state intersections, the initial layout is:

| Array | Entry layout | Bytes |
|---|---|---:|
| Page directory | overlap-list offset/count, edge-list offset/count (four u64), generation/status (two u32) | 40 P |
| Traversal-state directory | object start/end (two u64), edge-list offset (u64), count and role (two u32) | 32 R |
| Edge records | source-slot image offset (u64), owner-state id and edge role (two u32), target word/address (u64) | 24 E |
| Overlap lists | traversal-state ids (u32) | 4 X |
| Dirty snapshot | one bit per page, rounded to words | ceil(P/64) * 8 |
| Per-collection visited states | one bit per traversal state, rounded to words | ceil(R/64) * 8 |

The existing valid-start and semantic-mark bitmaps remain, each approximately
B/64 bytes. The provider adds its 12 KiB mapping and one bit per page. Allocate
edge arenas in bounded, reusable chunks; publish replacement records only
after every overlapping page has been successfully decoded. Checked integer
arithmetic and allocation limits are mandatory. Any exhaustion falls back to
the ordinary full marker before sweeping, with the cache invalidated.

Register the page-aligned covering span, including both boundary pages, while
caching only valid image object slots. Runtime allocations in image holes or
in a shared boundary page can cause extra dirty reports, but never become
image roots merely because the page is tracked. Do not register unmapped gaps.
For multiple mapped extents, apply this layout and registration per extent and
report the aggregate costs, including every provider handle. If any mutable
image extent cannot be covered safely, use the full marker for the collection.

At 64 MiB the page directory is 640 KiB and a dirty bitmap is 2 KiB. For the
measured approximately 1.70 M first-marked image objects alone, one state per
object costs about 52 MiB for the state directory. Additional unreached objects
and multiple roles can increase that count. E, R and X must be measured on the
actual image; they are not supplied by the dirty-page microbenchmark. Report cache
allocated/used bytes, RSS, state/edge counts and high-water marks with pause
timings. Do not hide these costs under the mark-time saving.

A traversal state is `(valid object start, scanner role)`, not just a pointer.
The same storage may be visited as a raw allocation, tagged slots, weak-table
storage or conservative words. Existing mark routines sometimes mark storage
and then scan its slots separately; one undifferentiated object-cache entry
would lose those semantics. State roles preserve the reference scanner's
ordering and conditions, including conservative integer candidates and
symbol/name/storage edges. Unsupported roles take the full-marker fallback.

The visited-state bitmap prevents replay cycles; it does not replace the
object semantic bitmap used by weak readers. Preserve first-mark return values
and conditional traversal from the original scanner. An edge whose traversal
depends on a first-mark result must retain that condition in its role flags.

Edges retain their role: strong tagged word, raw storage pointer, image state,
conservative candidate, or weak-table descriptor. Runtime targets are replayed
through their current runtime scanner, never through cached runtime contents.
Weak keys and values are not unconditional strong edge records.

Object extents and slot order allow per-object and per-page indexing of the
same records. The overlap lists include every state that depends on a page,
including a header controlling the size/type of slots on other pages. They
also include cross-object metadata dependencies, such as weak-table mode or
vector storage interpretation. A write in the middle of a large object must
invalidate its complete dependent state, not just an object whose start lies
on that page. Unknown extents/dependencies invalidate the whole cache.

## Collection boundary and rebuilding

The first GC treats **every image page dirty**, regardless of the provider's
initial empty result. This builds the complete graph and runtime-target lists.
The same rule applies after relocation, a failed/aborted collection, a cache
generation mismatch or changing collection modes. An all-dirty provider is a
correct slow path; it grants no skipping.

With all mutators stopped:

1. Freeze the actual precise roots, register roots, and the conservative root
   words/owner resolutions for this collection, before touching cached target
   records. Prepare the independent verification process if requested.
2. End the tracking epoch, copying its result to an independent dirty snapshot.
   Union any explicitly recorded dirty ranges and a forced-full invalidation.
3. Begin the next epoch **immediately, before collector writes**. It is then
   active throughout cache rebuild, marking, weak processing and sweep. This
   ordering works with both end-time PAGEMAP_SCAN reprotection and begin-time
   mprotect reset; no writes are permitted in the end/copy/begin gap.
4. Invalidate every traversal state intersecting/dependent on dirty pages.
   Re-decode those complete states from current image bytes. Replace their
   outgoing image and runtime edges, deleting superseded edges; never append
   to an old runtime-target list. New dependency extents are reindexed too.
5. Clear semantic marks and mark from the frozen roots. When an image state
   is first reached, set its semantic mark and replay its cached strong edges.
   A clean state's bytes are not read. Runtime targets use ordinary tracing;
   a runtime-to-image edge enters the same image-state worklist.
6. Run the existing weak fixed point with the reached table descriptors and
   current runtime/image semantic marks. Defer removals until the fixed point.
   Compare with the shadow result before any runtime reclamation.
7. Sweep runtime storage only, perform housekeeping, and resume mutators.
   Leave the new epoch active. Collector writes are retained for the next GC.

The cache is valid only for the current image identity, extent map and
relocation generation. Rebuilding reads the real current slots even if a
cached runtime address was freed/reused while its image owner was unreachable.
It never resolves runtime identities by an address saved from a former heap
layout. A moving/compacting operation invalidates the cache before subsequent
use; a later optimization may rewrite cache targets together with image slots.

## Audit of mark-bit readers

Audit scope: the generated collector in `scripts/nelisp-standalone-build.el`,
its direct `nl_boot_mark`/`nl_gc_mark_image` callers, and Lisp GC/introspection.
The direct bitmap is `nl_typed_alloc +216`; +224 is the valid-start bitmap.
These uses were searched separately rather than conflating the two bitmaps.

| Reader or user | Meaning and required treatment |
|---|---|
| `nl_gc_mark_image`, `nl_gc_mark_word`, `nl_gc_mark_slots`, `nl_gc_mark_vl_img` | First semantic visit / traversal suppression. Keep per-collection semantic marks. Implicitly marked is incorrect because it suppresses runtime children. |
| `nl_gc_mark_cons`, `nl_gc_mark_cons_view`, `nl_gc_mark_cons_payload`, `nl_symbol_mark_cell` | Image spine/cell traversal suppression, including weak metadata classification before the shortcut. Replace body traversal with state replay, preserving first-visit answers. |
| `nl_gc_weak_owner_live`, `nl_gc_weak_survives`, `nl_gc_weak_mark_word`, `nl_gc_weak_mark_endpoint` | Weak endpoint liveness and fixed-point progress. Use semantic reachability, not permanent allocation. Preserve current special cases for immortal image strings/scalars/interned symbols. |
| `nl_gc_conserv_pin` through `nl_boot_mark` | Queue membership and discovery of descendants. An image owner need not be pinned against movement, but its children still need traversal. Enqueue/replay its conservative state once; do not return “already scanned” merely because storage is permanent. |
| `nl_dump_compact_assign` (`bmarks` plus the inclusion bitmap at +376) | Selects serialized objects. Always run the existing full image/dump mark before assigning offsets. Never substitute an all-ones bitmap or serialize cached targets as roots. |
| `nl_boot_build`, `nl_boot_clear_marks`, collection reset/rollback/sweep and restore callers | Build/clear the semantic bitmap and manage its lifetime. Keep their allocation/start-map invariants; cache invalidation accompanies any rebuild/rollback. |
| `nl_boot_selftest_state` | Tests whether bitmap metadata exists, not which objects are reached. Keep reporting existence; an implicit-live convention must not fabricate this diagnostic bit. |
| `nl_gc_typed_*` / explicit `garbage-collect` census | Counts newly marked runtime objects (return value 2), excluding image objects (1). Replay must preserve that distinction and report cache memory separately. |
| Describe/heap reporting in `src/nelisp-gc.el` | Uses its Lisp root/reachable-set traversal and classification, with no direct read of +216. Preserve that API's reachability; do not replace it with image allocation membership. |
| Finalizers in `src/nelisp-gc.el` | `nelisp-gc-collect` consults `nelisp-gc-reachable-set` and a weak-key registry, not the native image bitmap. Do not change when callbacks fire by declaring all image keys reached. There is no `make-finalizer` reader arm in this collector to silently reinterpret. |

Thus “all valid image objects are implicitly live” is correct for sweep and
relocation eligibility, and insufficient for every traversal/weak/dump use
above. Retain the distinction explicitly in names and debug output.

## Weak tables and collector writes

A reached image table remains in the weak worklist even when its pages are
clean. Reconstruct/register the descriptor from the cache each collection;
do not rely on the previous collection's intrusive chain. Its metadata and
index/bucket/order storage remain strong structural edges exactly as in
`nl_gc_weak_note_table`, `nl_gc_weak_preserve_table` and the preserve helpers.
Do not strongly trace entry endpoints while preserving that storage.

Image key/value endpoints use the semantic bitmap and current special cases.
Runtime endpoints use current runtime marks. Apply `nl_gc_weak_keep`'s key,
value, key-or-value and key-and-value rules unchanged, iterating to a fixed
point. An eligible entry may introduce a runtime object reachable only from
that weak entry, whose new edges can activate an earlier entry. Unreached
image table storage is permanent, but must not activate its entries.

The initial prototype **records collector writes as dirty**, including weak
metadata slot 10 chain updates, chain unlinking, bucket/order rebuilding,
removals, index updates, and any relocation/housekeeping store. PAGEMAP_SCAN
sees native, raw, bulk and kernel stores. The mprotect fallback uses its
existing writer-unprotect/read preparation when an OS write could EFAULT,
marking the entire destination conservatively. Do not clear those marks after
the write. No unprotect-without-recording exclusion is allowed in this version.
Measure housekeeping's dirty-page fraction before considering an exclusion
protocol; exclusion would require separately proving summary invariance.

Conservative stack/register roots into an image object still resolve through
the valid start/hole/extent metadata. They activate the conservative cache
state and its runtime children. Interior raw words and precise Lisp words
remain distinct. Preserve the existing resolver's acceptance bounds rather than
broadening them merely because image storage is permanent. Cache storage itself
is excluded from conservative scanning.

## Restore, failure and default-off switch

Never dump open provider descriptors, their pointers or cache contents. Close
before save, use the existing full dump mark, and rebuild after loading. Finish
all loader relocation/watermark work before provider open. Start a new cache
generation with every page dirty, including image string/extents metadata.
Forked children conservatively discard tracking/cache and use full marking
until a fresh registration and complete rebuild. Parent tracking is unaffected.

Proposed switches are `NELISP_GC_IMAGE_DIRTY=1` and
`NELISP_GC_IMAGE_DIRTY_VERIFY=1`; both default off. Verify implies the prototype.
Select the ordinary versus cached mark closure once at collection entry;
the default-off path must keep the old marker and root/sweep behavior. No new
per-mutator-call setup, general store barrier or handwritten C helper is added.
The general native compiler may compile the Lisp scanners. Provider failure,
unsupported scanner roles and memory exhaustion select full tracing and record
the reason. No failure permits using a partial dirty set or partial cache.

## Shadow verification and acceptance

On Linux, fork a shadow process at the stopped collection boundary, **before**
candidate weak-chain/entry writes. Use the same frozen root and conservative
word snapshot in both processes; do not scan the fork helper's new stack and
call it the same root set. The child runs the original full marker with image
optimization disabled and no sweep. Its COW copy allows ordinary weak-chain
housekeeping without modifying the parent's graph or provider. Close inherited
tracking descriptors in the child and do not query its inherited pagemap fd.

The parent runs the cached marker and weak fixed point. Each process emits
the complete runtime live-storage identity set `(allocation class, address)`:
generic storage/views, typed conses, typed symbols, floats, string headers and
their required storage, including conservative pin states. Compare exact sets,
not counts or hashes alone; report missing and extra objects with their owning
image state/page when known. Also compare image semantic marks and retained
weak entries, since an endpoint error need not change the runtime set yet.
Only after equality may the parent sweep and commit weak removals. A mismatch
is a diagnostic fatal error before sweep, with a nonzero exit and GC/phase
identity. Child/pipe/timeout failure fails verification; it never means PASS.

Run this after **every** GC in focused tests and soaks, including the first
all-dirty collection. Keep the shadow's allocations/IPC/cache metadata out of
the root snapshots. Non-Linux verification needs an equivalent isolated oracle;
until implemented, report it unavailable and run the ordinary full collector.

The required negative control drops one genuinely dirty page before rebuilding
its summary, after placing a new runtime object solely behind an image edge on
that page. Scrub temporary roots and demonstrate that the full oracle reaches
the target through that edge. The faulty cached run must produce an actual
missing-runtime-identity comparison failure, not just an “injection enabled”
error. Preserve its nonzero exit, mismatch and page identity as evidence.

Before any default change, measure the gcstage0 fresh/package/Org-edit states
with the flag off/on, and separately with verification enabled. Reuse the
original commands and record source/binary/dump identities, per-phase pauses,
dirty fractions, cache sizes and rebuild/replay time. Run weak 24/24, GNU 56/56,
buffer 21/21 and all par rows with the flag on and again with verification.
The untouched r147 pin runs first; the formal build and full lane self-gate
still apply. Stage 2 review is required before default-on, independently of
whether the default-off prototype passes these checks.
