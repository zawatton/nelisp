# Portable Win64 GUI ZIP

One command builds a portable Windows x64 ZIP from the current checkout,
including uncommitted edits:

```sh
NELISP_TEST_SQLITE_DLL=/path/outside/the/tree/winsqlite3.dll \
  tools/win64/build-win64-zip.sh /path/to/NeLisp-Win64.zip
```

In the Notes workspace, wrap it in `bin/heavy-run.sh`.

The command:

1. Runs `tools/ai/win32-gui-regression.sh` into `target/win64-zip-build`, or
   into `$NELISP_WIN64_WORK` if set. The script:
   - builds a fresh `nelisp.exe` with the MinGW-w64 target `windows-x86_64`;
   - builds the Win32 GUI DLL `nelisp-win32-gui.dll`;
   - builds the stock runtime image `nemacs-win32.dump` from this tree;
   - runs the stock open, edit, save, split and quit smoke in a private Wine
     prefix.
2. Writes `OUTPUT-dll-sources.tar` with `tools/win64/fetch-dll-sources.sh`
   (see below).
3. Runs `tools/win64/package-win64.py RUN OUTPUT.zip DLLS SOURCES`. This step:
   - refuses a missing or incomplete DLL source archive;
   - refuses runs whose PE was built from another revision;
   - refuses runs whose sources were edited after the build;
   - refuses runs that contain `winsqlite3.dll`;
   - writes the ZIP, with the source archive beside it.

The ZIP has a single top-level folder, `NeLisp/`, containing:
- `Start NeLisp.cmd`: the public launcher. Its source is
  `tools/win64/Start NeLisp.cmd`.
- `README.txt`, from `tools/win64/README.txt.in`.
- `BUILD-INFO.txt`, which records:
  - the source revision (`git rev-parse HEAD`), branch and `git describe`;
  - whether local edits were present, with the changed paths and a SHA-256 of
    the diff and untracked files;
  - the PE version and SHA-256.
- `LICENSE`.
- `licenses/` (licence texts and `DLL-SOURCE.txt`), `bin/`, `lisp/`, `packages/`, `scripts/`, `src/` and `vendor/`.

`NELISP_TEST_SQLITE_DLL` is a Wine-only stand-in for Windows' `winsqlite3.dll`.
Only the build smoke uses it, by copying it into the Wine prefix's
`system32`. The script refuses a path inside the checkout, and the packager
refuses to ship it. Real Windows provides its own `winsqlite3.dll`.

Dependencies:
- a Linux NeLisp built from the same sources, as `target/nelisp` or named by
  `NELISP_WIN64_HOST_BIN`;
- GNU Emacs 31.1;
- MinGW-w64 GCC. Name it with `MINGW_CC` if it is not `x86_64-w64-mingw32-gcc`
  on `PATH`. For a relocated Debian toolchain, also put its `usr/bin` on `PATH`
  so the compiler finds `as` and `ld`, for example
  `PATH=$TC/usr/bin:$PATH MINGW_CC=$TC/usr/bin/x86_64-w64-mingw32-gcc-posix`;
- Wine (64-bit);
- Xvfb, xdotool and ImageMagick;
- Python 3.

Expect 20–40 minutes. The script refuses to overwrite an existing output file.

## Sources of the shipped DLLs

`OUTPUT-dll-sources.tar` is the complete corresponding source of the DLLs in
`bin/`: the MSYS2 source package (upstream source, patches, PKGBUILD) of every
package of `tools/win64/gnutls-dlls.tsv`, at the DLL's version, and a README.
`gettext-runtime` comes from the source package `gettext`, `libwinpthread` from
`winpthreads`. The archive is about 108 MB, 65 MB of it `winpthreads` (a clone
of the mingw-w64 repository). The notice in the ZIP,
`licenses/DLL-SOURCE.txt`, names the archive and its SHA-256.

- `tools/win64/fetch-dll-sources.sh NAME-dll-sources.tar [CACHE]` writes it.
  The same pins and name give the same bytes.
- `tools/win64/check-dll-sources.py [SOURCES]` fails when a DLL package has no
  source entry, a version or hash differs, or a file is missing.
- `tools/win64/verify-dll-signatures.sh` verifies the MSYS2 signatures of the
  binary and source packages.

To change a DLL version, update `gnutls-dlls.tsv` and, in the same commit, the
version, size and SHA-256 of its row in `gnutls-sources.tsv`.

## Release

Upload `NAME.zip` and `NAME-dll-sources.tar` together, in the same release, and
keep both available together: never publish or keep the ZIP alone. The
repository has no script or workflow which uploads the ZIP.
