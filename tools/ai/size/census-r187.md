# Code size census, 2026-12-26

Old = 48ddcac4 (the commit that pinned code-size 32074713); new = 3eccfac9
(lane/speed-base-r187).  Both are static `make standalone-reader` builds on one
machine; the old build reproduces the pinned number exactly.

Reproduce:

    python3 -I tools/ai/size/census.py NEW --units NEW_TREE/target/standalone-units/linux-x86_64-tco \
      --compare OLD --compare-units OLD_TREE/target/standalone-units/linux-x86_64-tco --dups

What the table says:

- Growth is +3.02 MB: builtin dispatch +1.64 MB (applyfn-reader.o, the native
  regexp and split-string leaves), generated native rows +0.92 MB, the GC
  stack map +0.32 MB (it is data, but lives in .text).
- Identical function bodies are worth only 0.27 MB, padding 0.30 MB.
- Not in the table: about 966,000 jumps were rel32 although rel8 reaches
  (about 3.5 MB); see `nelisp-asm-x86_64-relax`.
- A `NELISP_READER_DYNAMIC` build (the prebuilt cloud runtime) weighs
  35989056 at the same commit, 0.89 MB more than the static one.  About
  0.59 MB of that is extra NOP/INT3 padding (1025408 bytes against 439365);
  the other 0.3 MB is code, not attributed here (one visible part sits behind
  `nl_apply_builtin_leaf_325_w`).  The ratchet baseline is a static build.
  With the jumps relaxed the dynamic build weighs 32203256.

.text 35099609 (old 32074713, +3024896); file 47618920 (old 44422224)

| group | bytes | count | old bytes | old count | delta |
|---|---:|---:|---:|---:|---:|
| kernel: builtin dispatch (applyfn.o) | 8302464 | 4021 | 6666368 | 3389 | +1636096 |
| generated native rows | 16041600 | 1423 | 15200128 | 1366 | +841472 |
| table: GC stack map | 4323584 | 1 | 4004544 | 1 | +319040 |
| table: builtin names/arity/dispatch | 1648704 | 4 | 1552576 | 4 | +96128 |
| generated native rows (direct entries) | 1678080 | 874 | 1595520 | 831 | +82560 |
| kernel units | 3105177 | 2855 | 3055577 | 2847 | +49600 |
| **total** | 35099609 | 9178 | 32074713 | 8438 | +3024896 |

| unit | bytes | count | old bytes | old count | delta |
|---|---:|---:|---:|---:|---:|
| applyfn-reader.o | 9135040 | 3462 | 7452160 | 2861 | +1682880 |
| fxir-native.o | 16041600 | 1423 | 15200128 | 1366 | +841472 |
| ? | 4359936 | 11 | 4040256 | 10 | +319680 |
| fxir-native-direct.o | 1678080 | 874 | 1595520 | 831 | +82560 |
| combiner-cons-mxcache.o | 1018112 | 247 | 982208 | 245 | +35904 |
| str-to-float.o | 198400 | 105 | 172416 | 103 | +25984 |
| applyfn-frame-1.o | 189184 | 329 | 176704 | 298 | +12480 |
| combiner-apply-fix.o | 307968 | 151 | 299648 | 150 | +8320 |
| applyfn-frame-0.o | 195136 | 232 | 188160 | 232 | +6976 |
| driver.o | 342656 | 323 | 337536 | 323 | +5120 |
| arena.o | 104857 | 186 | 102937 | 185 | +1920 |
| reader-gc.o | 406848 | 367 | 405568 | 366 | +1280 |
| shim.o | 262016 | 209 | 261696 | 209 | +320 |
| reader-parser.o | 122048 | 135 | 122048 | 135 | +0 |
| reader-fileio.o | 98176 | 140 | 98176 | 140 | +0 |
| sf-frame-stack-find.o | 72640 | 57 | 72640 | 57 | +0 |
| sf-let-setup.o | 63936 | 50 | 63936 | 50 | +0 |
| alloc-str.o | 61504 | 86 | 61504 | 86 | +0 |
| reader-neln-demo.o | 40576 | 4 | 40576 | 4 | +0 |
| reader-lexer.o | 33664 | 87 | 33664 | 87 | +0 |
| string-blocks.o | 25024 | 36 | 25024 | 36 | +0 |
| rootstack.o | 24704 | 76 | 24704 | 76 | +0 |
| reader-catch-throw.o | 24448 | 29 | 24448 | 29 | +0 |
| sf-env-lookup-value.o | 23232 | 13 | 23232 | 13 | +0 |
| apply-lambda-inner.o | 22656 | 27 | 22656 | 27 | +0 |
| reader-capture.o | 15552 | 14 | 15552 | 14 | +0 |
| sf-frame-bind.o | 13760 | 19 | 13760 | 19 | +0 |
| mut-str-push.o | 12480 | 7 | 12480 | 7 | +0 |
| mirror-alias-stage.o | 10880 | 14 | 10880 | 14 | +0 |
| mirror-lookup.o | 10112 | 10 | 10112 | 10 | +0 |
| **total** | 35099609 | 9178 | 32074713 | 8438 | +3024896 |

| function (largest growth) | bytes | count | old bytes | old count | delta |
|---|---:|---:|---:|---:|---:|
| nl_stackmap_base | 4323584 | 1 | 4004544 | 1 | +319040 |
| nc_4417 | 106112 | 1 | 2368 | 1 | +103744 |
| nc_5074 | 89536 | 1 | 1600 | 1 | +87936 |
| nc_4714 | 113920 | 1 | 32448 | 1 | +81472 |
| nl_apply_builtin_leaf_322_w | 75968 | 1 | 2304 | 1 | +73664 |
| nc_4978 | 72512 | 1 | 6720 | 1 | +65792 |
| nc_4885 | 67264 | 1 | 1472 | 1 | +65792 |
| nc_5102 | 66368 | 1 | 1472 | 1 | +64896 |
| nc_4718 | 69376 | 1 | 5312 | 1 | +64064 |
| nc_4410 | 71744 | 1 | 9792 | 1 | +61952 |
| nc_4683 | 64960 | 1 | 4032 | 1 | +60928 |
| nc_4882 | 66240 | 1 | 6080 | 1 | +60160 |
| nc_4899 | 63296 | 1 | 3328 | 1 | +59968 |
| nc_4812 | 60928 | 1 | 1792 | 1 | +59136 |
| nl_rxc_first_cycle | 58560 | 1 | 0 | 0 | +58560 |
| nc_4573 | 60608 | 1 | 5120 | 1 | +55488 |
| nc_4694 | 62464 | 1 | 7168 | 1 | +55296 |
| nc_4404 | 55808 | 1 | 1280 | 1 | +54528 |
| bf_n2_direct_arity | 950080 | 1 | 895616 | 1 | +54464 |
| nc_4186 | 56704 | 1 | 3136 | 1 | +53568 |
| nc_4505 | 55424 | 1 | 1920 | 1 | +53504 |
| nc_5103 | 54400 | 1 | 1536 | 1 | +52864 |
| nc_4413 | 60608 | 1 | 8384 | 1 | +52224 |
| nc_4605 | 53824 | 1 | 2816 | 1 | +51008 |
| nl_rxc_emit_cycle | 50240 | 1 | 0 | 0 | +50240 |
| nc_4786 | 52096 | 1 | 2048 | 1 | +50048 |
| nc_4604 | 50176 | 1 | 2752 | 1 | +47424 |
| nc_4569 | 57536 | 1 | 10688 | 1 | +46848 |
| nc_4693 | 51776 | 1 | 5120 | 1 | +46656 |
| nc_5228 | 45760 | 1 | 0 | 0 | +45760 |
| **total** | 35099609 | 9178 | 32074713 | 8438 | +3024896 |

## Duplicates

- identical bodies: 127 groups, 206 redundant functions, 270272 bytes
- same opcode sequence, any operands (upper bound, not foldable as is): 2642841 bytes
- padding behind function bodies: 299734 bytes
  - 2 x 29120 B: nc_4463 nc_4615
  - 2 x 26304 B: nc_4210 nc_4874
  - 15 x 1792 B: nc_4697 nc_4835 nc_4836 nc_4837 nc_4844 nc_4845
  - 2 x 21952 B: nc_4549 nc_4662
  - 11 x 1408 B: nl_apply_builtin_leaf_320_w nl_apply_builtin_leaf_321_w nl_apply_builtin_leaf_353_w nl_apply_builtin_leaf_354_w nl_apply_builtin_leaf_355_w nl_apply_builtin_leaf_356_w
  - 2 x 9664 B: nc_5120 nc_5123
  - 2 x 9536 B: m5_rx_syntax_at m5_rx_g_syntax_at
  - 4 x 2880 B: nc_4848 nc_4892 nc_4894 nc_4920
  - 2 x 8128 B: nc_4917 nc_4918
  - 2 x 6400 B: nc_4166 nc_4430
  - 3 x 3072 B: nc_4285 nc_4286 nc_4287
  - 5 x 1216 B: nc_1014 nc_1015 nc_1023 nc_1025 nc_1027
  - 4 x 1600 B: nc_4100 nc_5148 nc_5149 nc_5188
  - 5 x 1152 B: nc_4160 nc_4871 nc_1035 nc_1036 nc_1072
  - 2 x 4352 B: nc_4531 nc_4982
  - 2 x 4096 B: nc_4320 nc_12035
  - 2 x 4032 B: nc_4359 nc_12011
  - 3 x 1920 B: nc_4695 nc_5178 nc_2009
  - 2 x 3520 B: nc_4262 nc_4931
  - 2 x 2944 B: wf_raw_eq nl_reader_native_pin_eq_slots
  - 3 x 1472 B: nc_4130 nc_4180 nc_5241
  - 3 x 1344 B: nc_4679 nc_1031 nc_2008
  - 3 x 1216 B: nc_1007 nc_1008 nc_1009
  - 2 x 2048 B: nl_apply_builtin_leaf_97_w nl_apply_builtin_leaf_98_w
  - 2 x 1920 B: nc_4305 nc_4310
  - 2 x 1920 B: nc_4425 nc_4426
  - 2 x 1728 B: wf_bytecode_w_eqw wf_aot_eq
  - 2 x 1664 B: nc_5281 nc_5282
  - 2 x 1600 B: nl_apply_builtin_leaf_67_w nl_apply_builtin_leaf_68_w
  - 2 x 1600 B: nl_apply_builtin_leaf_194_w nl_apply_builtin_leaf_195_w
