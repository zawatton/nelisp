# Image support on r58

The census base was 5ba1637bce82c268bfda7ce3120220d0d6199262. The image compatibility layer on that revision validated the shape of an image spec. Its availability predicate claimed seven formats, but the image size, flush, mask and metadata entry points signaled a window-system error on valid specs. The image cache size was a constant zero. The XCB redisplay path supported the spec's optional text fallback. [Image shim](https://github.com/zawatton/nelisp/blob/5ba1637bc/packages/emacs-lib-core/src/emacs-cc-image-1.el#L2-L113) · [Display replacement](https://github.com/zawatton/nelisp/blob/5ba1637bc/packages/emacs-lib-core/src/emacs-redisplay.el#L997-L1032)

## Batch census

Three batches of 10,000 calls per type, with an explicit type and a filename argument. Times are median microseconds per call, with the loop and error handler included. Each cell shows availability, the constructor outcome, availability time and constructor time. The GNU X11 build has PNG, JPEG, WebP, XPM and TIFF, plus the built-in bitmap types. Its GIF and SVG libraries were disabled. The preinstalled GNU 31.1 build was configured without X and reported nil for all nine types.

| Type | NeLisp r58 | GNU 31.1 X11 in batch | GNU 31.1 without X |
|---|---|---|---|
| PNG | t, spec, 7.35, 24.10 | t, spec, 1.27, 2.59 | nil, error, 0.61, 1.82 |
| JPEG | t, spec, 9.36, 29.29 | t, spec, 0.49, 1.47 | nil, error, 0.60, 3.19 |
| GIF | t, spec, 9.55, 24.03 | nil, error, 0.47, 2.02 | nil, error, 0.59, 4.41 |
| SVG | t, spec, 5.58, 26.95 | nil, error, 0.51, 2.59 | nil, error, 0.19, 3.23 |
| WebP | nil, error, 9.26, 93.63 | t, spec, 0.49, 1.56 | nil, error, 0.38, 5.49 |
| XPM | t, spec, 7.93, 41.49 | t, spec, 0.66, 1.42 | nil, error, 0.76, 4.69 |
| XBM | nil, error, 10.27, 110.51 | t, spec, 0.45, 1.42 | nil, error, 0.58, 3.07 |
| PBM | t, spec, 11.08, 27.36 | t, spec, 0.48, 2.30 | nil, error, 0.18, 3.85 |
| TIFF | t, spec, 7.42, 33.49 | t, spec, 0.50, 1.51 | nil, error, 0.18, 3.77 |

Explicit-type construction exercised validation and spec allocation. It performed no image file reads, decoding, pixel conversion, scaling or image-cache lookups in either runtime. The base has no NeLisp decoder or Cairo image surface to profile. The timings include scheduling and instrumentation noise and should be read as a census.

A single GNU 31.1 Xvfb run supplemented the batch data. The figures are milliseconds. The PNG is a generated 24 × 24 RGBA icon. The 1,948,304-byte JPEG comes from the public astronaut photo in scikit-image, resized to 2,560 × 2,560. GIF and SVG were unavailable on this GNU build. The display measurements include redisplay and an X11 paint, so the data does not assign their elapsed time to individual decoder, read, conversion, scaling or lookup phases. [Public photo](https://github.com/scikit-image/scikit-image/blob/v0.22.0/skimage/data/astronaut.png)

| Fixture | Create | Cold image-size | First redisplay after flush | Repeat redisplay | Flush | Clear |
|---|---:|---:|---:|---:|---:|---:|
| Generated PNG | 0.026 | 0.149 | 42.081 | 4.230 | 0.009 | 0.029 |
| Public JPEG | 0.011 | 289.123 | 1765.969 | 834.830 | 0.006 | 1.486 |

## Decoder and GUI boundary

- GNU 31.1 routes PNG through png_read_image, JPEG through jpeg_read_scanlines, GIF through DGifSlurp, SVG through librsvg and GdkPixbuf, and WebP through WebPDecodeRGB/RGBA or libwebpdemux for animation. The r58 compatibility functions did not call external decoders. F0 on 98bc33d98 distinguished external symbols that the reader can reach from installed libraries that it cannot map. [GNU image.c](https://github.com/emacs-mirror/emacs/blob/emacs-31.1/src/image.c) · [F0 inventory](https://github.com/zawatton/nelisp/blob/98bc33d98/tools/ffi-ext1/REPORT.md)
- NeLisp implements XPM, XBM and Netpbm in Lisp. Its optional native calls use a runtime extern table so a missing DSO cannot prevent process startup. The PNG path uses libpng's simplified interface. JPEG uses GdkPixbuf's checked JPEG loader, which calls libjpeg and handles its nonlocal error recovery. GIF uses giflib plus pixman's indexed-to-ARGB compositor. SVG renders through librsvg and Cairo. WebP and TIFF remain unavailable. The optional library table adds no fixed reader dispatch arms. [FFI decoders](../../packages/emacs-lib-core/src/emacs-cc-image-2.el)
- The GUI should call emacs-image-surface when a spec is visible. Its vector holds intrinsic width, intrinsic height, byte stride, the symbol cairo-argb32, and read-only, premultiplied native-endian bytes. Use image-size in pixels for layout and apply the drawing transform in Cairo. The owner of redisplay and painting can wire the consumer through the existing frontend at packages/nelisp-gui-xcb/src/nelisp-gui-frontend.el:666 and the Pango/Cairo painter at packages/nelisp-gui-xcb/src/nelisp-gui-pango.el:2515. The XCB setup is at packages/nelisp-gui-xcb/src/nelisp-gui-xcb.el:350.
- FFI byte transfers use the two helpers in emacs-cc-image-2.el. They currently call the existing bulk pointer byte primitives. A future provider can replace those two calls while keeping the decoder and surface APIs.

## Verification

The six focused image parity fixtures passed on the freestanding reader. The dynamic reader's required-codec gate checked exact expected bytes for all four optional formats and both GIF frames, including delays and animation-cache invalidation. A separate dynamic run kept the decoded 2,560 × 2,560 JPEG surface on a repeat lookup and returned 300 × 300 from image-size with a 300-pixel width cap.

Callgrind on the seven rows of bench/embark-load-ir.el used the same freestanding reader with separately built r58 and candidate heaps. Each row subtracts the instructions at zero iterations from the instructions at 2,000. The largest increase was 0.0006% Ir.

The tested reader binaries are shared by the two arms of the comparison. The freestanding and dynamic sizes were 35,276,776 and 36,126,128 bytes respectively. The C-core heap increased from 89,818,588 to about 90.1 MB. Both the base and candidate unsafe inventories counted 3,836 and failed the repository's older baseline. The binary-size ratchet also rejected the existing reader against its older ceiling. No Rust or generated native dispatch change is part of this branch.
