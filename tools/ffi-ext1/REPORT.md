# F0 external-library reachability

Base `54104048f2594470da2b72d301d0b2c72ad9d712`, the fetched `lane/speed-base-r56` tip. This census covers the requested GNU Emacs 31.1 external-library interfaces on Debian 13 x86-64 with glibc 2.41. The positive tests exercise the FFI from small inputs in fresh reader processes. They establish reachability of the named entry points and calls. Emacs feature parity, startup and lifetime behavior across threads, and every conditional GNU build path require separate tests. The scope follows the package's external-library rule and excludes GNU Emacs's C core and libgccjit. [FFI scope and ABI](../../packages/nl-ffi/README.org)

## Results

The static reader exercised 9 of 13 installed DSOs and resolved all 66 sampled symbols for those nine. The dynamic reader exercised all 13 and resolved all 118 sampled symbols. These counts include libwebpdemux as a separate DSO. Tree-sitter was the only skipped library. Each lookup is against the opened handle. The call fixture then uses the package's standard invocation engine. It may use a fixed row when available. The absolute filenames ensure the library actually opens even for a known SONAME.

| Library and GNU consumer | Static reader | Dynamic reader |
| --- | --- | --- |
| libxml2 2.9.14, `xml.c`, HTML and XML DOM | Parsed both documents, obtained root nodes and freed documents | Same |
| GnuTLS 3.8.9, `gnutls.c`, TLS and X.509 | Open refused in `libffi.so.8` while binding `strncmp` from libc, `:ifunc-symbol-via-relocation` | Initialized a client session, attached certificate credentials, set priority and freed both objects. Network handshake and record I/O were lookup-only. |
| librsvg 2.60.0, `image.c`, SVG | Open refused in `libatomic.so.1` on its own `__atomic_exchange_16` IFUNC | Parsed and rendered a 2×3 SVG and checked its intrinsic size. The seven-argument intrinsic-dimensions call was refused. |
| libpng 1.6.48, `image.c`, PNG | Decoded a one-pixel PNG using a C read callback. The nine-argument `png_get_IHDR` was refused. | Same |
| libjpeg-turbo 2.1.5 (`libjpeg.so.62.3.0`), `image.c`, JPEG | Open refused in libjpeg at `R_X86_64_DTPMOD64` (16), with an accompanying `__tls_get_addr` import | Decoded a one-pixel grayscale JPEG using the installed ABI 62. The fixture pins the 632-byte decoder layout to this DSO and checks the decoded sample. |
| libwebp 1.5.0 (`libwebp.so.7.1.10`), `image.c`, WebP | Read dimensions and decoded one transparent RGBA pixel | Same |
| libwebpdemux (`libwebpdemux.so.2.0.16`), `image.c`, animated WebP | Opened metadata and decoded a frame with the animation decoder API, using a single-frame input | Same |
| giflib (`libgif.so.7.2.0`), `image.c`, GIF | Loaded a valid GIF from a file and through a C memory callback, read frames with `DGifSlurp`, and closed both handles. | Same |
| zlib 1.3.1, `decompress.c`, region decompression | Initialized an LP64 `z_stream`, inflated `F0` and verified both output bytes, then ended the stream | Same |
| SQLite (`libsqlite3.so.0.8.6`), `sqlite.c`, SQL | Prepared `SELECT ?1` in memory, bound and read back `2.5`, finalized and closed | Same |
| tree-sitter, `treesit.c`, incremental parsing and queries | Skipped. No installed DSO found in the linker cache or under `/usr` or the supplied toolchain. | Same |
| HarfBuzz (`libharfbuzz.so.0.61020.0`), `hbfont.c`, shaping | Open refused in `libatomic.so.1` on `__atomic_exchange_16` | Shaped two characters with DejaVu Sans and checked the glyph records. GNU's custom Unicode callback installation was lookup-only. |
| Fontconfig (`libfontconfig.so.1.12.1`), `ftfont.c`, font discovery and matching | Parsed a family pattern, added a double property, and matched a real font using the fixture-owned Fontconfig configuration | Same |
| FreeType (`libfreetype.so.6.20.2`), `ftfont.c`, face and glyph handling | Opened DejaVu Sans, set the pixel size, found and loaded the glyph for `A`, and released the face | Same |

The current emacs-lib tree already has SQLite and FreeType FFI consumers. Its GNU compatibility entry points include XML, GnuTLS, images and tree-sitter. These entry points describe integration demand. A successful FFI call here does not establish how any of those wrappers is wired. Fontconfig is relevant for discovery and matching, FreeType for faces and glyphs, and HarfBuzz for shaping. GNU's SVG integration also needs GLib/GIO and GdkPixbuf services. Their loader dependencies were part of the librsvg open attempt. [emacs-lib-core source](../../packages/emacs-lib-core/src/)

### Loader and call boundary checks

- `nl-ffi-call` is the build-time table primitive. It signals `nelisp-unsupported-primitive` on the static reader. The Lisp invocation engine catches that and tries handle resolution. The dynamic reader's table includes `dlopen` and `dlsym`, and a table miss reaches a handle then `ptr-call` or `ptr-call-typed`. A bare known SONAME such as `libsqlite3.so.0`, `libgnutls.so.30`, or `libfreetype.so.6` registers **without a handle** on either reader. It needs an actual open to supply off-table symbols. An absolute path exercises the loader on both builds. [Invocation engine](../../packages/nl-ffi/src/nl-ffi.el)
- `DT_NEEDED`, `DT_INIT`, `DT_INIT_ARRAY`, `R_X86_64_IRELATIVE` and initial-exec `R_X86_64_TPOFF64` are implemented. Named `STT_GNU_IFUNC` binding has additional readiness checks for the defining object and TLS. Same-object named IFUNC relocation can still be rejected, as observed in libatomic. Standard `DT_RELR` is implemented at this base. The packed control DSO returns 42 after relocations and its array constructor. Legacy RELR tags still reject. `PT_GNU_RELRO` reprotection is missing. A DSO carrying that segment can open, so segment presence alone did not block the census. [Loader](../../packages/nl-ffi/src/nl-ffi-loader.el) · [Existing loader fixtures](../../packages/nl-ffi/test/fixtures/)
- General- and local-dynamic TLS need module identity, a DTV and compatible `__tls_get_addr` behavior. The loader rejects their relocation family and also rejects `TLSDESC`, `GOTTPOFF` and `TPOFF32`. The last two are other TLS encodings. Only the JPEG general-dynamic failure was seen as a first blocker in this inventory.
- The six-argument limit, `:float` input and return, and `:double` input positions five and six were all refused by the fallback interface. The fourth-position double control and the SQLite double return succeeded. Typed fallback currently uses 32 generated arms. The README's use of `:float` on fixed rows describes the Lisp type vocabulary and f64 rows. It does not provide a general binary32 ABI.
- The signature vocabulary has no aggregate or variadic descriptor. The control fixture resolves both such symbols but rejects those descriptors before entering C. The fixed-prefix subset of a variadic call is insufficient evidence of ABI support. SysV also requires the correct vector-register count for variadic calls.
- A C function pointer worked in a callback slot, including for libpng's read function. The `nelisp-eln-callback-context.c` adapter was also tested directly against the checked-root gateway, with a GC during the Lisp call and an arity failure reported through the context status. This is a narrow synchronous fixnum adapter. The existing one- and seven-word callback smoke also passed on both readers, including nested reentry and error paths. The separate GNU-produced `.eln` smoke could not produce its artifact because the supplied GNU 31.1 was configured without native compilation. These paths establish specific C and C-to-Lisp callback forms. The generic FFI has no Lisp closure registration, arbitrary signature trampoline or foreign-thread entry contract.
- The freestanding reader has no already-loaded libc. Mapping libc into it still does not establish the system linker's full startup, TLS, allocator, locale and thread contract. A dynamic reader already has a libc and must use its system `dlopen` path. Cold mapping into that address space risks duplicate runtime state and changing the thread pointer. Keep the smoke results scoped to the demonstrated calls. [Loader commentary](../../packages/nl-ffi/src/nl-ffi-loader.el)

## Ranked gaps and follow-up

Counts are libraries affected in the inspected GNU feature set. Rows overlap and represent work needed to remove a specific block. Loader counts use the first observed error and further prerequisites may surface after it clears. Effort and code size below are planning estimates, without an implementation or a linked size measurement.

| Rank | Gap and reach | Estimated work and binary cost |
| --- | --- | --- |
| 1 | Callback marshalling affects up to six libraries. PNG and GIF use memory input callbacks, JPEG installs source and error hooks, GnuTLS has logging/audit hooks, HarfBuzz uses custom Unicode hooks, and tree-sitter uses a text reader (source only). Several have alternate or optional paths. | Large for generic incoming callbacks. Reuse checked roots, define lifetime and thread admission, and keep packing, state and error policy in Lisp where possible. A shared native entry per supported ABI class, plus per-instance descriptors, avoids per-signature dispatch. PNG and JPEG error recovery still need feature-specific handling. |
| 2 | Named IFUNC resolution and initialization first block three static opens. GnuTLS TLS, librsvg SVG and HarfBuzz shaping. | Medium for a bounded relocation-phase experiment, large for a supported real-runtime contract. Lisp graph ordering, readiness and resolver handling need no outbound call arms. Verify deferred writes, IFUNC/TLS readiness, once-only resolution, and fallback behavior before counting a full feature gain. |
| 3 | More than six outbound arguments blocks two demonstrated calls on reachable configurations. PNG IHDR and SVG intrinsic dimensions. PNG per-field getters and older/simpler SVG dimension APIs can cover subsets. | Medium. Use a descriptor plus SysV register and stack packing. No new per-arity dispatch arms. A shared scalar stub is likely hundreds of bytes of native code, with additional descriptor preparation in Lisp. Measure linked text and total reader size on both builds. |
| 4 | GD TLS first blocks one static open, libjpeg. LD and TLSDESC are related support work with zero observed first blocks. | Large for module IDs, per-thread DTV, resolver linkage, and lifetime. A shared resolver and optional descriptor thunk have fixed native cost, likely hundreds of bytes to low KiB, plus Lisp and per-thread state. An ELF tag or relocation switch alone cannot establish compatibility. |
| 5 | Aggregate ABI affects tree-sitter's parsed-text and query APIs in the reviewed source. `TSInput`, `TSNode` and `TSPoint` are passed or returned by value. Zero installed cases verified. Struct pointers and output locations already work across multiple libraries. | Medium with feature-specific helpers and a proven call stub, large for general SysV aggregate classification, hidden return buffers, alignment and mixed register classes. Keep classification and packing data-driven. |
| 6 | Variadic calls affect Fontconfig's GNU discovery path (`FcPatternBuild`, `FcObjectSetBuild`). Typed add functions can express the same operations. SQLite's convenience formatters are outside the measured query workflow. | Small for typed Fontconfig helpers and zero native growth. Medium for generic varargs with promotions and SysV vector-count setup. The scalar stub can share the register/stack machinery. |
| 7 | Binary32 and late binary64 are verified ABI gaps with **zero demonstrated library or GNU feature unlocks** in this census. SQLite, PNG, SVG and Fontconfig's exercised double calls already fit. | Small to medium if included in the scalar stub. Six binary64 argument positions with two return classes would grow the current 32 arms to 128. Treating each of six positions and the return as GP, f32 or f64 can grow a naive dispatch to 2,187 arms. Use a data-driven stub, with binary32 conversion separate from binary64 placement. |
| 8 | `PT_GNU_RELRO` currently supplies no observed reachability gain. Standard RELR requires no additional support for the tested fixture. | Small to medium for RELRO ordering and page-boundary tests. Lisp loader bookkeeping and existing protection operations need no new call arms. |

**F1** should first prototype a single x86-64 SysV outbound scalar stub. Make PNG IHDR the installed acceptance case and SVG intrinsic dimensions the dynamic cross-check. Include binary32 and late binary64 in the same descriptor, with the synthetic controls as acceptance tests. Run the existing typed and integer call smoke and compare linked binary sizes. This prioritizes demonstrable coverage while testing the requested scalar design.

**F2** should investigate the three named IFUNC failures and the supported runtime contract for the static loader. Use the dynamic reader as the control for each actual dependency graph. Follow with GD/LD/TLSDESC for JPEG when there is a defined TLS ownership model. Include RELRO ordering when establishing the supported loader lifecycle.

**Later stages** can start with one library callback signature and one tree-sitter aggregate path once the matching tree-sitter DSO and grammar are installed. Reuse the checked-root gateway and Lisp-owned descriptors. Use Fontconfig's typed builders before adding general varargs, and use a C adapter only as a fixture for comparing ABI behavior.

## Reproduction

Run from the requested base with a GNU Emacs build toolchain and no user init. The census uses the installed x86-64 linker cache, `readelf`, `ldd`, a C compiler and Python 3.11 or later. Each case runs in a separate process and reports open, symbol coverage, last call, refusals and fixture result. The runner preserves per-reader source and output and per-library ELF/dependency inventories under its output directory. A reader exit of zero alone does not establish a fixture pass.

```sh
make standalone-reader
NELISP_READER_DYNAMIC=1 NELISP_STANDALONE_COLD_IMAGE=0 \
  NELISP_STANDALONE_READER_OUTPUT=target/nelisp-f0-dynamic make standalone-reader
python3 tools/ffi-ext1/probe.py target/nelisp target/nelisp-f0-dynamic
```

GNU 31.1 source touchpoints are `src/xml.c`, `src/gnutls.c`, the format loaders in `src/image.c`, `src/decompress.c`, `src/sqlite.c`, `src/treesit.c`, `src/hbfont.c` and `src/ftfont.c`. Symbol lists are curated samples. Some are public alternatives used by the fixtures, and some are version-specific entry points behind GNU's conditional builds or header macros.

## Verification record

| Reader built from the base | Bytes | SHA-256 |
| --- | ---: | --- |
| Static | 35,211,144 | `1b9e58b92ac7b6d35decc491921ba767dc26418639342a2eb80285463aa04e31` |
| Dynamic | 36,060,496 | `ba68068ddbe456f373306a2577b62e19de30bedd742eca18dfa717f8408823a3` |

`make ffi-loader` passed 37 cases covering dependencies, constructors, IFUNC and TLS. `make ffi-dsl` passed 20 cases on the dynamic reader. The dynamic fixed-table smoke passed libc, libm, SQLite, GnuTLS and FreeType checks. The ABI and checked-root gateway controls passed on both readers. The repository-wide check was also attempted and found failures in the base's doc200, partial, namespace and fallback inventories. Its mutation sweep was interrupted after restoring its injected change.
