# gc-pause1 follow-up 5 — CSV watch buckets

Merged r105 at `5baa1da7e`. The r105 control and the charset-cache
drop used one reader built from r105 runtime sources
(SHA-256 `aa74cb027107debf3907f4ee2b41ac620f095c8635f412d32fc5afd0456f039b`).
They shared the image-preload checkpoint and differed in the final
bake form that clears the charset run cache. The control image digest
was `0fe882391bcc3b5a6b39c7bf41eaa5fbcf414fdcf90025e27715125371a1b52e`
and the charset image digest was
`bc9f908cbcf61f3ee9c6a9f3af26f4f4e2db48e18dc9d15ee214607a5d45cc01`.

A Linux ptrace observer stopped at entry to `m5_fx_watch_address_slow`
and read the request and the four table words. At the exit event it
read the complete dependency table. Both runs used the standard CSV
driver with separate fresh processes and measured 200 calls minus
the zero-iteration, one-warm-up control. The observer did not modify
objects or the table in these census runs.

| Image | Empty at N=200 | One way | Two ways | Three ways | Four ways or saturated | Slow calls at N=0 | Slow calls at N=200 | CSV delta Ir |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| r105 | 121,229 | 9,496 | 341 | 6 | 0 | 10,100 | 10,220 | 25,122,409 |
| Charset drop on r105 | 121,150 | 9,648 | 274 | 0 | 0 | 10,076 | 10,196 | 25,090,644 |

Both images added 120 slow calls in the measured window. r105 put 96
of those addresses in empty buckets and 24 in the second way. The
charset image put all 120 in empty buckets. The local image pair
reproduced the layout change in the watcher, with the opposite direction
to the coordinator's r106 regression. An additional eight executions
of the charset image with `NELISP_COLD_FORCE_RELOCATE=1` also produced
120 first-way insertions and zero later-way hits in the measured loop.

`nl_fx_dependency_address` selects 17 high bits of the multiplied
word address (`scripts/nelisp-standalone-build.el:17674`). The first
two exact matches return from `m5_fx_watch_address`. Later matches use
`m5_fx_watch_address_slow` and the collision handler (34409–34450).
A controlled perturbation of the charset run's table installed two
colliding addresses ahead of a genuine CSV dependency at
`0x200001ac8980` after warm-up. That address was originally alone in
bucket 59,233. The perturbation preserved its address and mask and
placed it in way three. The same CSV loop then made 202 third-way
hits in addition to the 120 insertions. The returned value still
passed the row's assertion. This reproduces repeated hot slow-path
traffic without assigning the coordinator's r106 collision to a
specific local bucket.

An 18-bit index splits every old bucket into two without merging any
old buckets. Replaying the measured address sets with this index
reduced r105's three-way buckets from six to three. The charset
image's two-way buckets fell from 274 to 92. In the controlled
perturbation, both contenders share the same added bit and the hot
address has the opposite bit. The ordinary fast-path arithmetic,
slot width and saturated fallback can retain their current behavior.

The matched Callgrind window for the steady GC measured
602,778,160 Ir on r105 and 547,859,341 Ir on the unmodified charset
image, a 9.11% reduction. This is the local gain to preserve when
changing the watch table.
